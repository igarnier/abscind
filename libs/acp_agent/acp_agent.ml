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
    (string, string) result;
  on_prompt :
    session_id:string ->
    prompt:Acp.content_block list ->
    (Acp.stop_reason, string) result;
  on_cancel : session_id:string -> unit;
  on_close : session_id:string -> unit;
  on_delete : session_id:string -> unit;
  on_list : unit -> Acp.session_info list;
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
}

let rpc t = t.rpc

let rpc_error message = Jsonrpc.{ code = -32000; message; data = None }

let method_not_found method_ =
  Jsonrpc.{ code = -32601; message = "method not found: " ^ method_; data = None }

let strings_of_json = function
  | `List xs ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | `String s :: xs -> loop (s :: acc) xs
        | _ -> Error "expected an array of strings"
      in
      loop [] xs
  | _ -> Error "expected an array of strings"

let result_or_rpc = function
  | Ok value -> Ok value
  | Error message -> Error (rpc_error message)

let dispatch_request t method_ params =
  match method_ with
  | "initialize" -> (
      (* Version negotiation: we only speak [Acp.protocol_version], which is
         both "the same version" when the client asks for it and "the latest
         version we support" otherwise. The client decides whether to go
         on. *)
      match Acp.int_member "protocolVersion" params with
      | Some _ ->
          Ok (Acp.initialize_result ~agent_info:t.agent_info ~capabilities:t.capabilities ())
      | None ->
          Error
            Jsonrpc.
              {
                code = -32602;
                message = "initialize is missing protocolVersion";
                data = None;
              })
  | "authenticate" | "logout" -> Ok (Acp.obj [])
  | "session/new" -> (
      match Acp.string_member "cwd" params with
      | None ->
          Error
            Jsonrpc.
              { code = -32602; message = "session/new is missing cwd"; data = None }
      | Some cwd -> (
          let additional_directories =
            match Acp.member "additionalDirectories" params with
            | None -> Ok []
            | Some json -> strings_of_json json
          in
          let mcp_servers =
            Option.value (Acp.list_member "mcpServers" params) ~default:[]
          in
          let system_prompt = Acp.string_member "systemPrompt" params in
          match additional_directories with
          | Error message -> Error (rpc_error message)
          | Ok additional_directories ->
              result_or_rpc
                (match
                   t.handlers.on_new_session ~cwd ~additional_directories
                     ~mcp_servers ~system_prompt
                 with
                | Ok session_id -> Ok (Acp.new_session_result ~session_id)
                | Error message -> Error message)))
  | "session/prompt" -> (
      match Acp.string_member "sessionId" params with
      | None ->
          Error
            Jsonrpc.
              {
                code = -32602;
                message = "session/prompt is missing sessionId";
                data = None;
              }
      | Some session_id -> (
          match Acp.member "prompt" params with
          | None ->
              Error
                Jsonrpc.
                  {
                    code = -32602;
                    message = "session/prompt is missing prompt";
                    data = None;
                  }
          | Some prompt_json -> (
              match Acp.prompt_of_json prompt_json with
              | Error message -> Error (rpc_error message)
              | Ok prompt ->
                  result_or_rpc
                    (match t.handlers.on_prompt ~session_id ~prompt with
                    | Ok stop_reason -> Ok (Acp.prompt_result ~stop_reason)
                    | Error message -> Error message))))
  | "session/close" -> (
      match Acp.string_member "sessionId" params with
      | None -> Error (rpc_error "session/close is missing sessionId")
      | Some session_id ->
          t.handlers.on_close ~session_id;
          Ok (Acp.obj []))
  | "session/delete" -> (
      match Acp.string_member "sessionId" params with
      | None -> Error (rpc_error "session/delete is missing sessionId")
      | Some session_id ->
          t.handlers.on_delete ~session_id;
          Ok (Acp.obj []))
  | "session/list" -> (
      (* Everything fits in one page, so we never hand out a cursor and any
         cursor we receive is invalid. *)
      match Acp.member "cursor" params with
      | Some (`String _) ->
          Error
            Jsonrpc.{ code = -32602; message = "invalid cursor"; data = None }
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
  | _ -> Error (method_not_found method_)

let dispatch_notification t method_ params =
  match method_ with
  | "session/cancel" -> (
      match Acp.string_member "sessionId" params with
      | Some session_id -> t.handlers.on_cancel ~session_id
      | None -> Logs.warn (fun m -> m "session/cancel is missing sessionId"))
  | _ -> Logs.debug (fun m -> m "ignoring ACP notification %s" method_)

let create ~sw ~clock ~input ~write ~agent_info ~capabilities ~handlers =
  let rpc =
    Jsonrpc.Peer.create ~sw ~clock ~input ~write ~name:"acp-agent"
  in
  let t = { rpc; agent_info; capabilities; handlers } in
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
  | Error error ->
      Logs.warn (fun m -> m "failed to send session/update: %s" error.Jsonrpc.message)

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
  | Error error ->
      Logs.warn (fun m ->
          m "permission request failed: %s" error.Jsonrpc.message);
      None
  | Ok response -> Acp.permission_outcome_of_response response

let notify t method_ params = Jsonrpc.Peer.notify t.rpc method_ params
