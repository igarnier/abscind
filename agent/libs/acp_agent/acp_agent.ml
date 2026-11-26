(** ACP v1 agent role: the side that the mock and Claude adapters play.

    The agent owns the JSON-RPC peer, answers [initialize], [session/new],
    [session/prompt], [session/close], and emits [session/update] notifications.
    It can also send [session/request_permission] to the client. *)

type handlers = {
  on_new_session :
    cwd:string ->
    additional_directories:string list ->
    mcp_servers:Yojson.Safe.t list ->
    system_prompt:string option ->
    (string, Jsonrpc.Error.t) result;
  on_prompt :
    session_id:string ->
    prompt:Acp.content_block list ->
    (Acp.stop_reason, Jsonrpc.Error.t) result;
  on_cancel : session_id:string -> unit;
  on_load_session :
    session_id:string -> cwd:string -> mcp_servers:Yojson.Safe.t list -> (unit, Jsonrpc.Error.t) result;
  on_resume_session :
    session_id:string -> cwd:string -> mcp_servers:Yojson.Safe.t list -> (unit, Jsonrpc.Error.t) result;
  on_close : session_id:string -> unit;
  on_delete : session_id:string -> unit;
  on_list : unit -> Acp.session_info list;
  on_config_options : session_id:string -> Yojson.Safe.t list;
  on_set_config_option :
    session_id:string -> config_id:string -> value:Yojson.Safe.t -> (Yojson.Safe.t list, Jsonrpc.Error.t) result;
}

type t = {
  rpc : Jsonrpc.Peer.t;
      (* The connection to the client. Its request and notification handlers
         are set in [create] to dispatch into [handlers]. *)
  agent_info : Yojson.Safe.t;
      (* [{"name", "version"}], returned as [agentInfo] by [initialize]. *)
  capabilities : Yojson.Safe.t;
      (* Returned as [agentCapabilities] by [initialize]. It should match
         what [dispatch_request] and the handlers actually support. *)
  handlers : handlers;
      (* The adapter's callbacks. Fixed at creation: unlike [Acp_client],
         there is no [set_handlers]. *)
  mutable initialized : bool;
      (* Set by the first successful [initialize]. Until then, every other
         request is refused and notifications are dropped. Handlers start in
         arrival order, so a request pipelined right after [initialize] sees
         it set. *)
}

let rpc t = t.rpc

let no_config_options ~session_id:_ = []
let config_options_unsupported ~session_id:_ ~config_id:_ ~value:_ =
  Error (Jsonrpc.Error.method_not_found "session/set_config_option")

(* A session result with its config options, when it has some. *)
let with_config_options t ~session_id fields =
  match t.handlers.on_config_options ~session_id with
  | [] -> Acp.obj fields
  | options -> Acp.obj (fields @ [ ("configOptions", `List options) ])


let strings_of_json = function
  | `List xs ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | `String s :: xs -> loop (s :: acc) xs
        | _ -> Error "expected an array of strings"
      in
      loop [] xs
  | _ -> Error "expected an array of strings"

(* Decoding helpers: anything wrong with the params is [Invalid_params]. *)
let required name decode method_ params =
  match decode name params with
  | Some value -> Ok value
  | None ->
      Error
        (Jsonrpc.Error.invalid_params
           (Printf.sprintf "%s is missing %s" method_ name))

let invalid_params r = Result.map_error Jsonrpc.Error.invalid_params r

let ( let* ) = Result.bind

let initialize t method_ params =
  (* Version negotiation: we only speak [Acp.protocol_version], which is
     both "the same version" when the client asks for it and "the latest
     version we support" otherwise. The client decides whether to go
     on. *)
  let* _version = required "protocolVersion" Acp.int_member method_ params in
  Ok
    (Acp.initialize_result ~agent_info:t.agent_info
       ~capabilities:t.capabilities ())

(* Everything but [initialize], once it has succeeded. *)
let dispatch_initialized t method_ params =
  match method_ with
  | "authenticate" | "logout" -> Ok (Acp.obj [])
  | "session/new" ->
      let* cwd = required "cwd" Acp.string_member method_ params in
      let* additional_directories =
        match Acp.member "additionalDirectories" params with
        | None -> Ok []
        | Some json -> invalid_params (strings_of_json json)
      in
      let mcp_servers =
        Option.value (Acp.list_member "mcpServers" params) ~default:[]
      in
      let system_prompt = Acp.string_member "systemPrompt" params in
      let* session_id =
        t.handlers.on_new_session ~cwd ~additional_directories ~mcp_servers
          ~system_prompt
      in
      Ok (with_config_options t ~session_id [ ("sessionId", `String session_id) ])
  | "session/prompt" ->
      let* session_id = required "sessionId" Acp.string_member method_ params in
      let* prompt_json = required "prompt" Acp.member method_ params in
      let* prompt = invalid_params (Acp.prompt_of_json prompt_json) in
      let* stop_reason = t.handlers.on_prompt ~session_id ~prompt in
      Ok (Acp.prompt_result ~stop_reason)
  | ("session/load" | "session/resume") as m ->
      let* session_id = required "sessionId" Acp.string_member method_ params in
      let* cwd = required "cwd" Acp.string_member method_ params in
      let mcp_servers = Option.value (Acp.list_member "mcpServers" params) ~default:[] in
      let* () =
        if m = "session/load" then t.handlers.on_load_session ~session_id ~cwd ~mcp_servers
        else t.handlers.on_resume_session ~session_id ~cwd ~mcp_servers
      in
      Ok (with_config_options t ~session_id [])
  | "session/set_config_option" ->
      let* session_id = required "sessionId" Acp.string_member method_ params in
      let* config_id = required "configId" Acp.string_member method_ params in
      let* value = required "value" Acp.member method_ params in
      let* options = t.handlers.on_set_config_option ~session_id ~config_id ~value in
      Ok (Acp.obj [ ("configOptions", `List options) ])
  | "session/close" ->
      let* session_id = required "sessionId" Acp.string_member method_ params in
      t.handlers.on_close ~session_id;
      Ok (Acp.obj [])
  | "session/delete" ->
      let* session_id = required "sessionId" Acp.string_member method_ params in
      t.handlers.on_delete ~session_id;
      Ok (Acp.obj [])
  | "session/list" -> (
      (* Everything fits in one page, so we never hand out a cursor and any
         cursor we receive is invalid. *)
      match Acp.member "cursor" params with
      | Some (`String _) -> Error (Jsonrpc.Error.invalid_params "invalid cursor")
      | _ ->
          let sessions =
            match Acp.string_member "cwd" params with
            | None -> t.handlers.on_list ()
            | Some cwd ->
                List.filter
                  (fun (s : Acp.session_info) -> String.equal s.cwd cwd)
                  (t.handlers.on_list ())
          in
          Ok (Acp.list_sessions_result ~sessions ()))
  | _ -> Error (Jsonrpc.Error.method_not_found method_)

let dispatch_request t method_ params =
  match method_ with
  | "initialize" ->
      let result = initialize t method_ params in
      if Result.is_ok result then t.initialized <- true;
      result
  | _ when not t.initialized ->
      Error
        (Jsonrpc.Error.invalid_request
           (Printf.sprintf "%s before initialize" method_))
  | _ -> dispatch_initialized t method_ params

let dispatch_notification t method_ params =
  match method_ with
  | _ when not t.initialized ->
      Logs.warn (fun m -> m "ignoring %s before initialize" (Log_text.shown method_))
  | "session/cancel" -> (
      match Acp.string_member "sessionId" params with
      | Some session_id -> t.handlers.on_cancel ~session_id
      | None -> Logs.warn (fun m -> m "session/cancel is missing sessionId"))
  | _ -> Logs.debug (fun m -> m "ignoring ACP notification %s" (Log_text.shown method_))

let create ~sw ~clock ~input ~write ~agent_info ~capabilities ~handlers =
  let rpc =
    Jsonrpc.Peer.create ~sw ~clock ~input ~write ~name:"acp-agent" ()
  in
  let t = { rpc; agent_info; capabilities; handlers; initialized = false } in
  Jsonrpc.Peer.set_request_handler rpc (fun _ method_ params ->
      dispatch_request t method_ params);
  Jsonrpc.Peer.set_notification_handler rpc (fun _ method_ params ->
      dispatch_notification t method_ params);
  Jsonrpc.Peer.start rpc;
  t

let send_update t ~session_id ~update =
  match
    Jsonrpc.Peer.notify t.rpc "session/update"
      (Acp.session_update_params ~session_id ~update)
  with
  | Ok () -> ()
  | Error failure ->
      Logs.warn (fun m ->
          m "failed to send session/update: %s"
            (Jsonrpc.Peer.string_of_failure failure))

let request_permission t ~session_id ~tool_call ~options =
  let params =
    Acp.obj
      [
        ("sessionId", `String session_id);
        ("toolCall", tool_call);
        ("options", `List (List.map Acp.permission_option_to_json options));
      ]
  in
  match Jsonrpc.Peer.request t.rpc "session/request_permission" params with
  | Error failure ->
      Logs.warn (fun m ->
          m "permission request failed: %s"
            (Jsonrpc.Peer.string_of_failure failure));
      None
  | Ok response -> Acp.permission_outcome_of_response response

let notify t method_ params = Jsonrpc.Peer.notify t.rpc method_ params
let await_closed t = Jsonrpc.Peer.await_closed t.rpc
let flush ?timeout t = Jsonrpc.Peer.flush ?timeout t.rpc
