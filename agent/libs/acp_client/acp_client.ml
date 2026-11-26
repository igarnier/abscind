(** ACP v1 client role: the side that [agentd] plays.

    It owns the JSON-RPC peer, sends [initialize]/[session/new]/[session/prompt]
    /[session/cancel], and implements the agent -> client callbacks. Callbacks
    are provided by the caller; this module only handles the wire format. *)

type handlers = {
  on_update : Acp.session_update -> unit;
  on_permission : Acp.permission_request -> string option;
  on_read_file :
    path:string ->
    line:int option ->
    limit:int option ->
    (string, Jsonrpc.Error.t) result;
  on_write_file : path:string -> content:string -> (unit, Jsonrpc.Error.t) result;
  on_terminal_create :
    command:string ->
    args:string list ->
    env:(string * string) list ->
    cwd:string option ->
    output_byte_limit:int option ->
    (string, Jsonrpc.Error.t) result;
  on_terminal_output :
    terminal_id:string ->
    (string * bool * Acp.exit_status option, Jsonrpc.Error.t) result;
  on_terminal_wait :
    terminal_id:string -> (Acp.exit_status, Jsonrpc.Error.t) result;
  on_terminal_kill : terminal_id:string -> (unit, Jsonrpc.Error.t) result;
  on_terminal_release : terminal_id:string -> (unit, Jsonrpc.Error.t) result;
}

(* A client that does not implement a method answers as if it did not exist,
   which is what the spec asks for a capability it did not advertise. *)
let unavailable method_ = Error (Jsonrpc.Error.method_not_found method_)

let default_handlers ~on_update =
  {
    on_update;
    on_permission = (fun _ -> None);
    on_read_file = (fun ~path:_ ~line:_ ~limit:_ -> unavailable "fs/read_text_file");
    on_write_file = (fun ~path:_ ~content:_ -> unavailable "fs/write_text_file");
    on_terminal_create =
      (fun ~command:_ ~args:_ ~env:_ ~cwd:_ ~output_byte_limit:_ ->
        unavailable "terminal/create");
    on_terminal_output = (fun ~terminal_id:_ -> unavailable "terminal/output");
    on_terminal_wait = (fun ~terminal_id:_ -> unavailable "terminal/wait_for_exit");
    on_terminal_kill = (fun ~terminal_id:_ -> unavailable "terminal/kill");
    on_terminal_release = (fun ~terminal_id:_ -> unavailable "terminal/release");
  }

type t = {
  rpc : Jsonrpc.Peer.t;
      (* The connection to the agent. Its request and notification handlers
         are set in [create] to dispatch into [handlers]. *)
  mutable handlers : handlers;
      (* Looked up on each incoming message rather than captured in [create],
         so [set_handlers] applies to requests that arrive afterwards. *)
  mutable init_result : Yojson.Safe.t option;
      (* The raw result of the last successful [initialize]; [None] before
         that. Only used by [agent_capabilities]. *)
  sessions : (string, unit) Hashtbl.t;
      (* The sessions this connection opened (A4): the only ids the agent
         may name in what it sends. See [session_check]. *)
  mutable refused : int;  (* Requests refused for naming another session. *)
  mutable dropped : int;  (* Notifications dropped for the same reason. *)
}

let rpc t = t.rpc

let strings_of_json json =
  match json with
  | `List xs ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | `String s :: xs -> loop (s :: acc) xs
        | _ -> Error "expected an array of strings"
      in
      loop [] xs
  | _ -> Error "expected an array of strings"

let env_of_json json =
  match json with
  | `List xs ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | (`Assoc _ as item) :: xs -> (
            match
              (Acp.string_member "name" item, Acp.string_member "value" item)
            with
            | Some name, Some value -> loop ((name, value) :: acc) xs
            | _ -> Error "terminal env entry is missing name or value")
        | _ -> Error "terminal env must be an array of objects"
      in
      loop [] xs
  | _ -> Error "terminal env must be an array"

(* Decoding helpers: anything wrong with the params is [Invalid_params]. *)
let required name decode method_ params =
  match decode name params with
  | Some value -> Ok value
  | None ->
      Error
        (Jsonrpc.Error.invalid_params
           (Printf.sprintf "%s is missing %s" method_ name))

let invalid_params r = Result.map_error Jsonrpc.Error.invalid_params r

let optional name decode params =
  match Acp.member name params with
  | None -> Ok []
  | Some json -> invalid_params (decode json)

(* An optional scalar: absent or null is [None]; present, it has its type
   and range, or the request is refused, never read as absent (C8). *)
let optional_int name ~min params =
  match Acp.member name params with
  | None | Some `Null -> Ok None
  | Some _ -> (
      match Acp.int_member name params with
      | Some n when n >= min -> Ok (Some n)
      | _ -> Error (Jsonrpc.Error.invalid_params (Printf.sprintf "%s must be an integer of at least %d" name min)))

let optional_string name params =
  match Acp.member name params with
  | None | Some `Null -> Ok None
  | Some (`String s) -> Ok (Some s)
  | Some _ -> Error (Jsonrpc.Error.invalid_params (name ^ " must be a string"))

let ( let* ) = Result.bind

let serve handlers method_ params =
  let terminal_id () = required "terminalId" Acp.string_member method_ params in
  match method_ with
  | "session/request_permission" -> (
      let* request = invalid_params (Acp.permission_request_of_params params) in
      match handlers.on_permission request with
      | Some option_id -> Ok (Acp.permission_response_selected option_id)
      | None -> Ok Acp.permission_response_cancelled)
  | "fs/read_text_file" ->
      let* path = required "path" Acp.string_member method_ params in
      let* line = optional_int "line" ~min:1 params in
      let* limit = optional_int "limit" ~min:0 params in
      let* content = handlers.on_read_file ~path ~line ~limit in
      Ok (Acp.obj [ ("content", `String content) ])
  | "fs/write_text_file" ->
      let* path = required "path" Acp.string_member method_ params in
      let* content = required "content" Acp.string_member method_ params in
      let* () = handlers.on_write_file ~path ~content in
      Ok (Acp.obj [])
  | "terminal/create" ->
      let* command = required "command" Acp.string_member method_ params in
      let* args = optional "args" strings_of_json params in
      let* env = optional "env" env_of_json params in
      let* cwd = optional_string "cwd" params in
      let* output_byte_limit = optional_int "outputByteLimit" ~min:0 params in
      let* terminal_id =
        handlers.on_terminal_create ~command ~args ~env ~cwd
          ~output_byte_limit
      in
      Ok (Acp.obj [ ("terminalId", `String terminal_id) ])
  | "terminal/output" ->
      let* terminal_id = terminal_id () in
      let* output, truncated, exit_status =
        handlers.on_terminal_output ~terminal_id
      in
      Ok (Acp.terminal_output_result ~output ~truncated ~exit_status)
  | "terminal/wait_for_exit" ->
      let* terminal_id = terminal_id () in
      let* status = handlers.on_terminal_wait ~terminal_id in
      Ok (Acp.terminal_exit_status status)
  | "terminal/kill" ->
      let* terminal_id = terminal_id () in
      let* () = handlers.on_terminal_kill ~terminal_id in
      Ok (Acp.obj [])
  | "terminal/release" ->
      let* terminal_id = terminal_id () in
      let* () = handlers.on_terminal_release ~terminal_id in
      Ok (Acp.obj [])
  | _ -> Error (Jsonrpc.Error.method_not_found method_)

(* The session a message names, against this connection's own (A4). The
   rule, per method, is in the .mli: a sessionId that is present must be a
   string naming one of [t.sessions]; an absent one is left to [serve] and
   the decoders, which require it where agentd keys its own state by it
   (session/update, session/request_permission) and not for fs/* and
   terminal/*, which the workspace serves whatever the session. *)
let session_check t params =
  match Acp.member "sessionId" params with
  | None -> Ok ()
  | Some (`String id) when Hashtbl.mem t.sessions id -> Ok ()
  | Some other -> Error other

(* How a refused id appears in the log: as sent if it is a valid id
   (letters, digits and a little punctuation, at most 128), else not at
   all. *)
let shown_id = function
  | `String id when Acp.valid_session_id id -> id
  | _ -> "(not a valid session id)"

(* The first refusal of a connection is logged with what it named; the
   rest are only counted, and the counts logged when it closes: an agent
   must not be able to spend the log's budget, which the whole host
   shares. *)
let log_first_refusal t what method_ id =
  if t.refused + t.dropped = 1 then
    Logs.warn (fun m ->
        m "%s %s for session %s, not one of this connection's: further ones are counted"
          what (Log_text.shown method_) (shown_id id))

let dispatch_request t method_ params =
  match session_check t params with
  | Ok () -> serve t.handlers method_ params
  | Error id ->
      t.refused <- t.refused + 1;
      log_first_refusal t "refused" method_ id;
      Error (Jsonrpc.Error.invalid_params "sessionId is not a session of this connection")

let dispatch_notification t method_ params =
  match method_ with
  | "session/update" when Result.is_error (session_check t params) ->
      t.dropped <- t.dropped + 1;
      log_first_refusal t "dropped" method_
        (Option.value (Acp.member "sessionId" params) ~default:`Null)
  | "session/update" -> (
      match Acp.session_update_of_params params with
      | Ok update -> t.handlers.on_update update
      | Error message ->
          Logs.warn (fun m -> m "invalid session/update: %s" message))
  | _ -> Logs.debug (fun m -> m "ignoring ACP notification %s" (Log_text.shown method_))

let create ~sw ~clock ~input ~write ~handlers =
  let rpc =
    Jsonrpc.Peer.create ~sw ~clock ~input ~write ~name:"agentd-acp-client" ()
  in
  let t =
    { rpc; handlers; init_result = None; sessions = Hashtbl.create 1; refused = 0; dropped = 0 }
  in
  Jsonrpc.Peer.set_request_handler rpc (fun _ method_ params ->
      dispatch_request t method_ params);
  Jsonrpc.Peer.set_notification_handler rpc (fun _ method_ params ->
      dispatch_notification t method_ params);
  Jsonrpc.Peer.start rpc;
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Jsonrpc.Peer.await_closed rpc;
      if t.refused + t.dropped > 0 then
        Logs.warn (fun m ->
            m "the agent named a session not of this connection: %d requests refused, %d notifications dropped"
              t.refused t.dropped);
      `Stop_daemon);
  t

let set_handlers t handlers = t.handlers <- handlers

(* A call succeeded but its result does not have the expected shape. *)
let bad_result message = Error (Jsonrpc.Peer.Bad_result message)

let initialize t ~client_info ?capabilities () =
  let* result =
    Jsonrpc.Peer.request t.rpc "initialize"
      (Acp.initialize_params ~client_info ?capabilities ())
      ~timeout:30.0
  in
  (* The agent answers with the version it will speak. If that is not ours,
     the spec says to close the connection and tell the user. *)
  match Acp.int_member "protocolVersion" result with
  | Some version when version = Acp.protocol_version ->
      t.init_result <- Some result;
      Ok result
  | Some version ->
      Jsonrpc.Peer.close t.rpc;
      bad_result
        (Printf.sprintf "agent speaks ACP version %d, but only version %d is \
                         supported"
           version Acp.protocol_version)
  | None ->
      Jsonrpc.Peer.close t.rpc;
      bad_result "initialize result is missing protocolVersion"

let agent_capabilities t =
  match t.init_result with
  | Some result -> Acp.member "agentCapabilities" result
  | None -> None

(* A valid id in session/new's result. *)
let new_session_id result =
  match Acp.string_member "sessionId" result with
  | Some session_id when Acp.valid_session_id session_id -> Some session_id
  | _ -> None

let new_session t ~cwd ?additional_directories ?mcp_servers ?system_prompt ?(claim = fun _ -> true) () =
  let claimed = ref false in
  let* result =
    Jsonrpc.Peer.request t.rpc "session/new"
      (Acp.new_session_params ~cwd ?additional_directories ?mcp_servers
         ?system_prompt ())
      ~timeout:30.0
      (* The session is the connection's as the result is read, before
         anything the agent sends after it. *)
      ~on_result:(fun result ->
        match new_session_id result with
        | Some id when claim id ->
            claimed := true;
            Hashtbl.replace t.sessions id ()
        | _ -> ())
  in
  match (new_session_id result, Acp.string_member "sessionId" result) with
  | Some session_id, _ when !claimed -> Ok session_id
  | Some _, _ -> bad_result "session/new result: a sessionId already in use"
  | None, Some _ -> bad_result "session/new result: an invalid sessionId (letters, digits, -_.:, at most 128)"
  | None, None -> bad_result "session/new result is missing sessionId"

let prompt t ~session_id ~prompt =
  let* result =
    Jsonrpc.Peer.request t.rpc "session/prompt"
      (Acp.prompt_params ~session_id ~prompt)
  in
  match Acp.string_member "stopReason" result with
  | Some reason -> Ok (Acp.stop_reason_of_string reason)
  | None -> bad_result "session/prompt result is missing stopReason"

let list_sessions t ?cwd ?cursor () =
  let* result =
    Jsonrpc.Peer.request t.rpc "session/list"
      (Acp.list_sessions_params ?cwd ?cursor ())
      ~timeout:30.0
  in
  match Acp.list_sessions_result_of_json result with
  | Ok page -> Ok page
  | Error message -> bad_result message

let cancel t ~session_id =
  Jsonrpc.Peer.notify t.rpc "session/cancel" (Acp.cancel_params ~session_id)

(* session/load (the agent replays the conversation as updates first) and
   session/resume (no replay). The id is ours, so the session is the
   connection's before the request goes, for the replay. If the agent
   refuses it, it is no longer, unless it already was. *)
let reopen_session meth t ~session_id ~cwd ?(mcp_servers = []) () =
  let already = Hashtbl.mem t.sessions session_id in
  Hashtbl.replace t.sessions session_id ();
  match
    Jsonrpc.Peer.request t.rpc meth
      (Acp.obj
         [ ("sessionId", `String session_id); ("cwd", `String cwd); ("mcpServers", `List mcp_servers) ])
      ~timeout:60.0
  with
  | Ok _ -> Ok ()
  | Error _ as e ->
      if not already then Hashtbl.remove t.sessions session_id;
      e

let load_session = reopen_session "session/load"
let resume_session = reopen_session "session/resume"

let close_session t ~session_id =
  match
    Jsonrpc.Peer.request t.rpc "session/close" (Acp.close_params ~session_id)
      ~timeout:5.0
  with
  | Ok _ -> Ok ()
  (* An agent that does not implement session/close is fine: teardown still
     proceeds by stopping the process. *)
  | Error (Remote { code = Method_not_found; _ }) -> Ok ()
  | Error failure -> Error failure
