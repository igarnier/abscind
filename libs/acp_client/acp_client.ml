(** ACP v1 client role: the side that [agentd] plays.

    It owns the JSON-RPC peer, sends [initialize]/[session/new]/[session/prompt]
    /[session/cancel], and implements the agent -> client callbacks. Callbacks
    are provided by the caller; this module only handles the wire format. *)

type handlers = {
  on_update : Acp.session_update -> unit;
  on_permission : Acp.permission_request -> string option;
  on_read_file :
    path:string -> line:int option -> limit:int option -> (string, string) result;
  on_write_file : path:string -> content:string -> (unit, string) result;
  on_terminal_create :
    command:string ->
    args:string list ->
    env:(string * string) list ->
    cwd:string option ->
    output_byte_limit:int option ->
    (string, string) result;
  on_terminal_output :
    terminal_id:string ->
    (string * bool * Acp.exit_status option, string) result;
  on_terminal_wait : terminal_id:string -> (Acp.exit_status, string) result;
  on_terminal_kill : terminal_id:string -> (unit, string) result;
  on_terminal_release : terminal_id:string -> (unit, string) result;
}

let unavailable name =
  Error (Printf.sprintf "agentd does not implement %s" name)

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
}

let rpc t = t.rpc

let rpc_error message =
  Jsonrpc.{ code = -32000; message; data = None }

let result_or_rpc = function
  | Ok value -> Ok value
  | Error message -> Error (rpc_error message)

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

let dispatch_request t method_ params =
  match method_ with
  | "session/request_permission" -> (
      match Acp.permission_request_of_params params with
      | Error message -> Error (rpc_error message)
      | Ok request -> (
          match t.handlers.on_permission request with
          | Some option_id ->
              Ok (Acp.permission_response_selected option_id)
          | None -> Ok Acp.permission_response_cancelled))
  | "fs/read_text_file" -> (
      match Acp.string_member "path" params with
      | None -> Error (rpc_error "fs/read_text_file is missing path")
      | Some path ->
          let line = Acp.int_member "line" params in
          let limit = Acp.int_member "limit" params in
          result_or_rpc
            (match t.handlers.on_read_file ~path ~line ~limit with
            | Ok content -> Ok (Acp.obj [ ("content", `String content) ])
            | Error message -> Error message))
  | "fs/write_text_file" -> (
      match
        (Acp.string_member "path" params, Acp.string_member "content" params)
      with
      | Some path, Some content ->
          result_or_rpc
            (match t.handlers.on_write_file ~path ~content with
            | Ok () -> Ok (Acp.obj [])
            | Error message -> Error message)
      | _ -> Error (rpc_error "fs/write_text_file is missing path or content"))
  | "terminal/create" -> (
      match Acp.string_member "command" params with
      | None -> Error (rpc_error "terminal/create is missing command")
      | Some command -> (
          let args =
            match Acp.member "args" params with
            | None -> Ok []
            | Some json -> strings_of_json json
          in
          let env =
            match Acp.member "env" params with
            | None -> Ok []
            | Some json -> env_of_json json
          in
          match (args, env) with
          | Error message, _ | _, Error message ->
              Error (rpc_error message)
          | Ok args, Ok env ->
              let cwd = Acp.string_member "cwd" params in
              let output_byte_limit = Acp.int_member "outputByteLimit" params in
              result_or_rpc
                (match
                   t.handlers.on_terminal_create ~command ~args ~env ~cwd
                     ~output_byte_limit
                 with
                | Ok terminal_id ->
                    Ok (Acp.obj [ ("terminalId", `String terminal_id) ])
                | Error message -> Error message)))
  | "terminal/output" -> (
      match Acp.string_member "terminalId" params with
      | None -> Error (rpc_error "terminal/output is missing terminalId")
      | Some terminal_id ->
          result_or_rpc
            (match t.handlers.on_terminal_output ~terminal_id with
            | Ok (output, truncated, exit_status) ->
                Ok
                  (Acp.terminal_output_result ~output ~truncated ~exit_status)
            | Error message -> Error message))
  | "terminal/wait_for_exit" -> (
      match Acp.string_member "terminalId" params with
      | None -> Error (rpc_error "terminal/wait_for_exit is missing terminalId")
      | Some terminal_id ->
          result_or_rpc
            (match t.handlers.on_terminal_wait ~terminal_id with
            | Ok status -> Ok (Acp.terminal_exit_status status)
            | Error message -> Error message))
  | "terminal/kill" -> (
      match Acp.string_member "terminalId" params with
      | None -> Error (rpc_error "terminal/kill is missing terminalId")
      | Some terminal_id ->
          result_or_rpc
            (match t.handlers.on_terminal_kill ~terminal_id with
            | Ok () -> Ok (Acp.obj [])
            | Error message -> Error message))
  | "terminal/release" -> (
      match Acp.string_member "terminalId" params with
      | None -> Error (rpc_error "terminal/release is missing terminalId")
      | Some terminal_id ->
          result_or_rpc
            (match t.handlers.on_terminal_release ~terminal_id with
            | Ok () -> Ok (Acp.obj [])
            | Error message -> Error message))
  | _ ->
      Error
        Jsonrpc.
          {
            code = -32601;
            message = "method not found: " ^ method_;
            data = None;
          }

let dispatch_notification t method_ params =
  match method_ with
  | "session/update" -> (
      match Acp.session_update_of_params params with
      | Ok update -> t.handlers.on_update update
      | Error message ->
          Logs.warn (fun m -> m "invalid session/update: %s" message))
  | _ -> Logs.debug (fun m -> m "ignoring ACP notification %s" method_)

let create ~sw ~clock ~input ~write ~handlers =
  let rpc =
    Jsonrpc.Peer.create ~sw ~clock ~input ~write ~name:"agentd-acp-client"
  in
  let t = { rpc; handlers; init_result = None } in
  Jsonrpc.Peer.set_request_handler rpc (fun _ method_ params ->
      dispatch_request t method_ params);
  Jsonrpc.Peer.set_notification_handler rpc (fun _ method_ params ->
      dispatch_notification t method_ params);
  Jsonrpc.Peer.start rpc;
  t

let set_handlers t handlers = t.handlers <- handlers

let initialize t ~client_info ?capabilities () =
  match
    Jsonrpc.Peer.request t.rpc "initialize"
      (Acp.initialize_params ~client_info ?capabilities ())
      ~timeout:30.0
  with
  | Error error -> Error error
  | Ok result -> (
      (* The agent answers with the version it will speak. If that is not
         ours, the spec says to close the connection and tell the user. *)
      match Acp.int_member "protocolVersion" result with
      | Some version when version = Acp.protocol_version ->
          t.init_result <- Some result;
          Ok result
      | version ->
          Jsonrpc.Peer.close t.rpc;
          Error
            (rpc_error
               (match version with
               | Some v ->
                   Printf.sprintf
                     "agent speaks ACP version %d, but only version %d is \
                      supported"
                     v Acp.protocol_version
               | None -> "initialize result is missing protocolVersion")))

let agent_capabilities t =
  match t.init_result with
  | Some result -> Acp.member "agentCapabilities" result
  | None -> None

let new_session t ~cwd ?additional_directories ?mcp_servers ?system_prompt () =
  match
    Jsonrpc.Peer.request t.rpc "session/new"
      (Acp.new_session_params ~cwd ?additional_directories ?mcp_servers
         ?system_prompt ())
      ~timeout:30.0
  with
  | Error error -> Error error
  | Ok result -> (
      match Acp.string_member "sessionId" result with
      | Some session_id -> Ok session_id
      | None -> Error (rpc_error "session/new response is missing sessionId"))

let prompt t ~session_id ~prompt =
  match
    Jsonrpc.Peer.request t.rpc "session/prompt"
      (Acp.prompt_params ~session_id ~prompt)
  with
  | Error error -> Error error
  | Ok result -> (
      match Acp.string_member "stopReason" result with
      | Some reason -> Ok (Acp.stop_reason_of_string reason)
      | None -> Error (rpc_error "session/prompt response is missing stopReason"))

let list_sessions t ?cwd ?cursor () =
  match
    Jsonrpc.Peer.request t.rpc "session/list"
      (Acp.list_sessions_params ?cwd ?cursor ())
      ~timeout:30.0
  with
  | Error error -> Error error
  | Ok result -> result_or_rpc (Acp.list_sessions_result_of_json result)

let cancel t ~session_id =
  Jsonrpc.Peer.notify t.rpc "session/cancel" (Acp.cancel_params ~session_id)

let close_session t ~session_id =
  match
    Jsonrpc.Peer.request t.rpc "session/close" (Acp.close_params ~session_id)
      ~timeout:5.0
  with
  | Ok _ -> Ok ()
  | Error error ->
      (* A method-not-found here just means the agent did not advertise
         session/close; teardown still proceeds by closing the process. *)
      if error.Jsonrpc.code = -32601 then Ok () else Error error
