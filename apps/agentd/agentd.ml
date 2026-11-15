(** agentd: the ACP client, HTTP/SSE surface, and adapter supervisor. *)

open Cmdliner

type adapter_kind = Mock | Claude

type session_state = Ready | Busy | Closed

type session = {
  id : string;
  cwd : string;
  title : string;
  created_at : float;
  mutable state : session_state;
  client : Acp_client.t;
  close : unit Eio.Promise.u;
  kill_adapter : unit -> unit;
  mutable turns : int;
}

type approval = {
  id : string;
  session_id : string;
  tool_call : Yojson.Safe.t;
  options : Acp.permission_option list;
  created_at : float;
  mutable resolved : bool;
  resolver : string option Eio.Promise.u;
}

type 'a ctx = {
  sw : Eio.Switch.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  fs : Eio.Fs.dir_ty Eio.Path.t;
  mgr : 'a Eio.Process.mgr;
  workspace : Workspace.t;
  eventlog : Eventlog.t;
  sessions : (string, session) Hashtbl.t;
  approvals : (string, approval) Hashtbl.t;
  adapter_exe : string;
  adapter_name : string;
  approval_timeout : float;
  mutable next_approval : int;
}

let now () = Unix.gettimeofday ()

let session_summary (session : session) =
  `Assoc
    [
      ("id", `String session.id);
      ("cwd", `String session.cwd);
      ("title", `String session.title);
      ("createdAt", `Float session.created_at);
      ( "state",
        `String
          (match session.state with
          | Ready -> "ready"
          | Busy -> "busy"
          | Closed -> "closed") );
    ]

let append_event ctx ~session_id ~kind ~fields =
  Eventlog.append ctx.eventlog ~session_id ~kind ~fields

let append ctx ~session_id ~kind ~fields =
  ignore (append_event ctx ~session_id ~kind ~fields)

let find_session ctx id =
  match Hashtbl.find_opt ctx.sessions id with
  | Some session -> Ok session
  | None -> Error "session not found"

let find_approval ctx id =
  match Hashtbl.find_opt ctx.approvals id with
  | Some approval -> Ok approval
  | None -> Error "approval not found"

let cancel_approvals ctx session_id =
  let selected =
    Hashtbl.fold
      (fun id approval acc ->
        if approval.session_id = session_id && not approval.resolved then
          id :: acc
        else acc)
      ctx.approvals []
  in
  List.iter
    (fun id ->
      match Hashtbl.find_opt ctx.approvals id with
      | None -> ()
      | Some approval ->
          approval.resolved <- true;
          (try Eio.Promise.resolve approval.resolver None
           with Invalid_argument _ -> ());
          append ctx ~session_id ~kind:"approval_resolved"
            ~fields:
              [
                ("approvalId", `String approval.id);
                ("outcome", `String "cancelled");
              ])
    selected

let handle_permission ctx (request : Acp.permission_request) =
  let id = Printf.sprintf "approval-%d" ctx.next_approval in
  ctx.next_approval <- ctx.next_approval + 1;
  let promise, resolver = Eio.Promise.create () in
  let approval =
    {
      id;
      session_id = request.session_id;
      tool_call = request.tool_call;
      options = request.options;
      created_at = now ();
      resolved = false;
      resolver;
    }
  in
  Hashtbl.replace ctx.approvals id approval;
  append ctx ~session_id:request.session_id ~kind:"approval_required"
    ~fields:
      [
        ("approvalId", `String id);
        ("toolCall", request.tool_call);
        ( "options",
          `List (List.map Acp.permission_option_to_json request.options) );
      ];
  let result =
    match
      Eio.Time.with_timeout ctx.clock ctx.approval_timeout (fun () ->
          Ok (Eio.Promise.await promise))
    with
    | Ok option_id -> option_id
    | Error `Timeout ->
        if not approval.resolved then (
          approval.resolved <- true;
          append ctx ~session_id:request.session_id ~kind:"approval_resolved"
            ~fields:
              [
                ("approvalId", `String id);
                ("outcome", `String "timeout");
              ]);
        None
  in
  Hashtbl.remove ctx.approvals id;
  result

let resolve_approval ctx id ~decision ~option_id =
  match find_approval ctx id with
  | Error e -> Error e
  | Ok approval ->
      if approval.resolved then Error "approval already resolved"
      else
        let matches_id option =
          match option_id with
          | None -> false
          | Some wanted -> String.equal option.Acp.option_id wanted
        in
        let chosen =
          match List.find_opt matches_id approval.options with
          | Some option -> Some option
          | None -> (
              match decision with
              | "allow" ->
                  List.find_opt
                    (fun option ->
                      String.length option.Acp.kind >= 5
                      && String.sub option.Acp.kind 0 5 = "allow")
                    approval.options
              | _ ->
                  List.find_opt
                    (fun option ->
                      String.length option.Acp.kind >= 6
                      && String.sub option.Acp.kind 0 6 = "reject")
                    approval.options)
        in
        approval.resolved <- true;
        let selected = Option.map (fun option -> option.Acp.option_id) chosen in
        (try Eio.Promise.resolve approval.resolver selected
         with Invalid_argument _ -> ());
        append ctx ~session_id:approval.session_id ~kind:"approval_resolved"
          ~fields:
            [
              ("approvalId", `String id);
              ( "outcome",
                `String
                  (match selected with
                  | Some option_id -> "selected:" ^ option_id
                  | None -> "cancelled") );
            ];
        Ok ()

let start_turn ctx session prompt =
  match session.state with
  | Closed -> Error "session is closed"
  | Busy -> Error "session is busy"
  | Ready ->
      session.state <- Busy;
      let turn_id = Printf.sprintf "%s-%d" session.id session.turns in
      session.turns <- session.turns + 1;
      let prompt_text =
        prompt
        |> List.filter_map (function Acp.Text text -> Some text | _ -> None)
        |> String.concat "\n"
      in
      let started =
        append_event ctx ~session_id:session.id ~kind:"turn_started"
          ~fields:
            [
              ("turnId", `String turn_id);
              ("prompt", `String prompt_text);
            ]
      in
      Eio.Fiber.fork ~sw:ctx.sw (fun () ->
          let result =
            Acp_client.prompt session.client ~session_id:session.id ~prompt
          in
          (match session.state with Busy -> session.state <- Ready | _ -> ());
          match result with
          | Ok stop_reason ->
              append ctx ~session_id:session.id ~kind:"turn_completed"
                ~fields:
                  [
                    ("turnId", `String turn_id);
                    ( "stopReason",
                      `String (Acp.string_of_stop_reason stop_reason) );
                  ]
          | Error error ->
              append ctx ~session_id:session.id ~kind:"turn_failed"
                ~fields:
                  [
                    ("turnId", `String turn_id);
                    ("message", `String (Jsonrpc.Peer.string_of_failure error));
                  ]);
      Ok (turn_id, started.Eventlog.seq)

let cancel_session ctx session =
  ignore (Acp_client.cancel session.client ~session_id:session.id);
  append ctx ~session_id:session.id ~kind:"cancel_requested" ~fields:[];
  cancel_approvals ctx session.id

let close_session ctx session =
  session.state <- Closed;
  cancel_approvals ctx session.id;
  (match Acp_client.close_session session.client ~session_id:session.id with
  | Ok () -> ()
  | Error error ->
      Logs.warn (fun m ->
          m "session/close failed: %s" (Jsonrpc.Peer.string_of_failure error)));
  session.kill_adapter ();
  (try Eio.Promise.resolve session.close () with Invalid_argument _ -> ());
  Hashtbl.remove ctx.sessions session.id;
  append ctx ~session_id:session.id ~kind:"session_closed" ~fields:[]

(* The error a workspace failure is reported to the agent with. Bad paths
   are the agent's mistake ([Invalid_params]); missing files and commands
   are [Resource_not_found]; the rest is our failure ([Internal_error]). *)
let rpc_error (error : Workspace.error) =
  let message = Workspace.error_message error in
  let path p = Some (Acp.obj [ ("path", Acp.str p) ]) in
  match error with
  | Outside_workspace p | Not_a_directory p | Is_a_directory p ->
      Jsonrpc.Error.invalid_params ?data:(path p) message
  | Not_found p -> Acp.Error.resource_not_found ?data:(path p) message
  | Command_not_found command ->
      Acp.Error.resource_not_found
        ~data:(Acp.obj [ ("command", Acp.str command) ])
        message
  | Unknown_terminal terminal_id -> Acp.Error.terminal_not_found ~terminal_id
  | Permission_denied _ | Io_error _ | Spawn_failed _ ->
      Jsonrpc.Error.internal_error message

let workspace result = Result.map_error rpc_error result

let read_stderr ctx ~session_sw stream =
  Eio.Fiber.fork_daemon ~sw:session_sw (fun () ->
      let reader = Eio.Buf_read.of_flow ~max_size:(1024 * 1024) stream in
      let rec loop () =
        match Eio.Buf_read.line reader with
        | line ->
            if String.trim line <> "" then
              Logs.info (fun m -> m "adapter: %s" line);
            loop ()
        | exception End_of_file -> `Stop_daemon
      in
      loop ())

let create_session ctx ~cwd ~title =
  match Workspace.resolve ctx.workspace cwd with
  | Error e -> Error (Workspace.error_message e)
  | Ok cwd ->
      let close_promise, close_resolver = Eio.Promise.create () in
      let sw_ready, sw_ready_resolver = Eio.Promise.create () in
      Eio.Fiber.fork ~sw:ctx.sw (fun () ->
          Eio.Switch.run @@ fun session_sw ->
          Eio.Promise.resolve sw_ready_resolver session_sw;
          Eio.Promise.await close_promise);
      let session_sw = Eio.Promise.await sw_ready in
      let fail message =
        (try Eio.Promise.resolve close_resolver () with Invalid_argument _ -> ());
        Error message
      in
      try
        let child_in, parent_out = Eio.Process.pipe ~sw:session_sw ctx.mgr in
        let parent_in, child_out = Eio.Process.pipe ~sw:session_sw ctx.mgr in
        let parent_err, child_err = Eio.Process.pipe ~sw:session_sw ctx.mgr in
        let adapter_proc =
          Eio.Process.spawn ~sw:session_sw ctx.mgr ~stdin:child_in
            ~stdout:child_out ~stderr:child_err [ ctx.adapter_exe ]
        in
        (* The adapter has its own copies of these ends. Closing ours means
           its death gives us an end of file, which fails pending requests
           instead of leaving them waiting forever. *)
        Eio.Flow.close child_in;
        Eio.Flow.close child_out;
        Eio.Flow.close child_err;
        let kill_adapter () =
          try Eio.Process.signal adapter_proc Sys.sigterm with _ -> ()
        in
        read_stderr ctx ~session_sw parent_err;
        let input = Eio.Buf_read.of_flow ~max_size:(8 * 1024 * 1024) parent_in in
        let write text = Eio.Flow.copy_string text parent_out in
        let handlers =
          {
            Acp_client.on_update =
              (fun (update : Acp.session_update) ->
                append ctx ~session_id:update.session_id ~kind:"session_update"
                  ~fields:
                    [
                      ("acpType", `String update.kind);
                      ("update", update.update);
                    ]);
            on_permission = handle_permission ctx;
            on_read_file =
              (fun ~path ~line ~limit ->
                workspace (Workspace.read_text_file ctx.workspace ~path ~line ~limit));
            on_write_file =
              (fun ~path ~content ->
                workspace (Workspace.write_text_file ctx.workspace ~path ~content));
            on_terminal_create =
              (fun ~command ~args ~env ~cwd ~output_byte_limit ->
                workspace
                  (Workspace.create_terminal ctx.workspace ~command ~args ~env
                     ~cwd ~output_byte_limit));
            on_terminal_output =
              (fun ~terminal_id ->
                workspace
                  (Workspace.output ctx.workspace ~terminal_id));
            on_terminal_wait =
              (fun ~terminal_id ->
                workspace
                  (Workspace.wait_for_exit ctx.workspace ~terminal_id));
            on_terminal_kill =
              (fun ~terminal_id ->
                workspace
                  (Workspace.kill ctx.workspace ~terminal_id));
            on_terminal_release =
              (fun ~terminal_id ->
                workspace
                  (Workspace.release ctx.workspace ~terminal_id));
          }
        in
        let client =
          Acp_client.create ~sw:session_sw ~clock:ctx.clock ~input ~write
            ~handlers
        in
        let client_info =
          Acp.client_info ~name:"agentd" ~version:"0.1.0"
        in
        match Acp_client.initialize client ~client_info () with
        | Error error ->
            fail
              (Printf.sprintf "initialize failed: %s" (Jsonrpc.Peer.string_of_failure error))
        | Ok _ -> (
            match Acp_client.new_session client ~cwd () with
            | Error error ->
                fail
                  (Printf.sprintf "session/new failed: %s"
                     (Jsonrpc.Peer.string_of_failure error))
            | Ok id ->
                let session =
                  {
                    id;
                    cwd;
                    title;
                    created_at = now ();
                    state = Ready;
                    client;
                    close = close_resolver;
                    kill_adapter;
                    turns = 0;
                  }
                in
                Hashtbl.replace ctx.sessions id session;
                append ctx ~session_id:id ~kind:"session_created"
                  ~fields:
                    [ ("cwd", `String cwd); ("title", `String title) ];
                Ok session)
      with exn ->
        fail (Printf.sprintf "failed to start adapter: %s" (Printexc.to_string exn))

let sse_response ctx session_id request =
  let after =
    match Http_util.header request "last-event-id" with
    | Some value -> Option.value (int_of_string_opt value) ~default:0
    | None -> Http_util.query_int request "after" 0
  in
  let headers =
    Http.Header.of_list
      [
        ("content-type", Sse.content_type);
        ("cache-control", "no-cache");
        ("connection", "keep-alive");
        ("access-control-allow-origin", "*");
      ]
  in
  let response = Http.Response.make ~status:`OK ~headers () in
  let replay, stream =
    Eventlog.subscribe ctx.eventlog ~session_id ~after
  in
  `Expert
    ( response,
      fun _ic oc ->
        let write event =
          Eio.Buf_write.string oc
            (Sse.event ~id:event.Eventlog.seq
               (Yojson.Safe.to_string (Eventlog.to_json event)));
          Eio.Buf_write.flush oc
        in
        Fun.protect
          ~finally:(fun () ->
            Eventlog.unsubscribe ctx.eventlog ~session_id stream)
          (fun () ->
            List.iter write replay;
            let rec loop () =
              match
                Eio.Time.with_timeout ctx.clock 15.0 (fun () ->
                    Ok (Eio.Stream.take stream))
              with
              | Ok event ->
                  write event;
                  loop ()
              | Error `Timeout ->
                  Eio.Buf_write.string oc Sse.keepalive;
                  Eio.Buf_write.flush oc;
                  loop ()
            in
            try loop () with Eio.Io _ -> ()))

let json_of_prompt body =
  match Acp.member "prompt" body with
  | Some (`String text) -> Ok [ Acp.Text text ]
  | Some json -> Acp.prompt_of_json json
  | None -> Error "missing prompt"

let handle_request ctx request body =
  let open Http_util in
  let segments = split_path (path request) in
  match (meth request, segments) with
  | `OPTIONS, _ -> `Response (preflight ())
  | `GET, [ "v1"; "health" ] ->
      `Response
        (respond_json ~status:`OK
           (`Assoc
             [
               ("ok", `Bool true);
               ("adapter", `String ctx.adapter_name);
               ("sessions", `Int (Hashtbl.length ctx.sessions));
               ("approvals", `Int (Hashtbl.length ctx.approvals));
             ]))
  | `GET, [ "v1"; "sessions" ] ->
      let sessions =
        Hashtbl.fold (fun _ session acc -> session_summary session :: acc) ctx.sessions []
      in
      `Response (respond_json ~status:`OK (`Assoc [ ("sessions", `List sessions) ]))
  | `POST, [ "v1"; "sessions" ] -> (
      match read_json body with
      | Error e -> `Response (respond_error ~status:`Bad_request ~code:"bad_json" ~message:e)
      | Ok json -> (
          let cwd =
            Option.value (Acp.string_member "cwd" json) ~default:(Workspace.root ctx.workspace)
          in
          let title =
            Option.value (Acp.string_member "title" json)
              ~default:(Filename.basename cwd)
          in
          match create_session ctx ~cwd ~title with
          | Error e ->
              `Response (respond_error ~status:`Bad_request ~code:"session_create_failed" ~message:e)
          | Ok session ->
              `Response
                (respond_json ~status:`Created (session_summary session))))
  | `GET, [ "v1"; "sessions"; id ] -> (
      match find_session ctx id with
      | Error e -> `Response (respond_error ~status:`Not_found ~code:"not_found" ~message:e)
      | Ok session ->
          `Response (respond_json ~status:`OK (session_summary session)))
  | `POST, [ "v1"; "sessions"; id; "turns" ] -> (
      match find_session ctx id with
      | Error e -> `Response (respond_error ~status:`Not_found ~code:"not_found" ~message:e)
      | Ok session -> (
          match read_json body with
          | Error e ->
              `Response (respond_error ~status:`Bad_request ~code:"bad_json" ~message:e)
          | Ok json -> (
              match json_of_prompt json with
              | Error e ->
                  `Response (respond_error ~status:`Bad_request ~code:"bad_prompt" ~message:e)
              | Ok prompt -> (
                  match start_turn ctx session prompt with
                  | Error e ->
                      `Response (respond_error ~status:`Conflict ~code:"turn_rejected" ~message:e)
                  | Ok (turn_id, seq) ->
                      `Response
                        (respond_json ~status:`Accepted
                           (`Assoc
                             [
                               ("turnId", `String turn_id);
                               ("seq", `Int seq);
                             ]))))))
  | `GET, [ "v1"; "sessions"; id; "events" ] -> (
      match find_session ctx id with
      | Error e -> `Response (respond_error ~status:`Not_found ~code:"not_found" ~message:e)
      | Ok _ -> sse_response ctx id request)
  | `POST, [ "v1"; "sessions"; id; "cancel" ] -> (
      match find_session ctx id with
      | Error e -> `Response (respond_error ~status:`Not_found ~code:"not_found" ~message:e)
      | Ok session ->
          cancel_session ctx session;
          `Response (respond_json ~status:`Accepted (`Assoc [ ("ok", `Bool true) ])))
  | `DELETE, [ "v1"; "sessions"; id ] -> (
      match find_session ctx id with
      | Error e -> `Response (respond_error ~status:`Not_found ~code:"not_found" ~message:e)
      | Ok session ->
          close_session ctx session;
          `Response (respond_empty ~status:`No_content))
  | `GET, [ "v1"; "approvals" ] ->
      let session_filter = query_param request "sessionId" in
      let approvals =
        Hashtbl.fold
          (fun _ approval acc ->
            if approval.resolved then acc
            else
              match session_filter with
              | Some id when not (String.equal id approval.session_id) -> acc
              | _ ->
                  `Assoc
                    [
                      ("id", `String approval.id);
                      ("sessionId", `String approval.session_id);
                      ("toolCall", approval.tool_call);
                      ( "options",
                        `List
                          (List.map Acp.permission_option_to_json
                             approval.options) );
                      ("createdAt", `Float approval.created_at);
                    ]
                  :: acc)
          ctx.approvals []
      in
      `Response (respond_json ~status:`OK (`Assoc [ ("approvals", `List approvals) ]))
  | `POST, [ "v1"; "approvals"; id ] -> (
      match find_approval ctx id with
      | Error e -> `Response (respond_error ~status:`Not_found ~code:"not_found" ~message:e)
      | Ok _ -> (
          match read_json body with
          | Error e ->
              `Response (respond_error ~status:`Bad_request ~code:"bad_json" ~message:e)
          | Ok json ->
              let decision =
                Option.value (Acp.string_member "decision" json) ~default:"deny"
              in
              let option_id = Acp.string_member "optionId" json in
              (match resolve_approval ctx id ~decision ~option_id with
              | Ok () ->
                  `Response (respond_json ~status:`OK (`Assoc [ ("ok", `Bool true) ]))
              | Error e ->
                  `Response (respond_error ~status:`Conflict ~code:"approval_failed" ~message:e))))
  | _ ->
      `Response
        (respond_error ~status:`Not_found ~code:"not_found"
           ~message:"no such route")

let make_server ctx =
  let callback _conn request body = handle_request ctx request body in
  Cohttp_eio.Server.make_response_action ~callback ()

let mkdir_p path =
  let rec loop path =
    if path = "/" || path = "." || path = "" then ()
    else if Sys.file_exists path then ()
    else (
      loop (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  in
  loop path

let resolve_adapter ~kind ~adapter_cmd =
  match adapter_cmd with
  | Some path -> path
  | None ->
      let name =
        match kind with Mock -> "mock_adapter" | Claude -> "claude_adapter"
      in
      let candidate =
        Filename.concat (Filename.dirname Sys.executable_name)
          ("../" ^ name ^ "/" ^ name ^ ".exe")
      in
      if Sys.file_exists candidate then candidate else name

let run kind port workspace_root approval_timeout adapter_cmd =
  Logs.set_reporter (Logs_fmt.reporter ());
  Logs.set_level (Some Logs.Info);
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  mkdir_p workspace_root;
  let fs = Eio.Stdenv.fs env in
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let net = Eio.Stdenv.net env in
  let workspace =
    Workspace.create ~sw ~fs ~mgr ~root:workspace_root ~output_limit:(1024 * 1024)
  in
  let eventlog = Eventlog.create () in
  let adapter_exe = resolve_adapter ~kind ~adapter_cmd in
  let adapter_name =
    match kind with Mock -> "mock" | Claude -> "claude"
  in
  let ctx =
    {
      sw;
      clock;
      fs;
      mgr;
      workspace;
      eventlog;
      sessions = Hashtbl.create 8;
      approvals = Hashtbl.create 8;
      adapter_exe;
      adapter_name;
      approval_timeout;
      next_approval = 1;
    }
  in
  let socket =
    Eio.Net.listen ~sw ~backlog:64 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
  in
  let actual_port =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, p) -> p
    | _ -> port
  in
  Printf.printf "AGENTD_READY {\"port\":%d}\n%!" actual_port;
  Logs.info (fun m -> m "agentd listening on http://127.0.0.1:%d" actual_port);
  let stop, stop_resolver = Eio.Promise.create () in
  let shutting_down = ref false in
  let shutdown () =
    if not !shutting_down then (
      shutting_down := true;
      Hashtbl.iter
        (fun _ session ->
          session.kill_adapter ();
          try Eio.Promise.resolve session.close () with Invalid_argument _ -> ())
        ctx.sessions;
      try Eio.Promise.resolve stop_resolver () with Invalid_argument _ -> ())
  in
  Sys.set_signal Sys.sigterm (Sys.Signal_handle (fun _ -> shutdown ()));
  Sys.set_signal Sys.sigint (Sys.Signal_handle (fun _ -> shutdown ()));
  let server = make_server ctx in
  Cohttp_eio.Server.run ~stop ~on_error:(fun exn ->
      Logs.err (fun m -> m "server error: %s" (Printexc.to_string exn)))
    socket server

let adapter =
  Arg.value
    (Arg.opt
       (Arg.enum [ ("mock", Mock); ("claude", Claude) ])
       Mock
       (Arg.info [ "adapter" ] ~docv:"KIND"
          ~doc:"Which ACP adapter to run."))

let port =
  Arg.value
    (Arg.opt Arg.int 8787
       (Arg.info [ "port" ] ~docv:"PORT"
          ~doc:"Port to listen on (0 picks a free port)."))

let workspace =
  Arg.value
    (Arg.opt Arg.string "./workspace"
       (Arg.info [ "workspace" ] ~docv:"DIR" ~doc:"Workspace root."))

let approval_timeout =
  Arg.value
    (Arg.opt Arg.float 300.0
       (Arg.info [ "approval-timeout" ] ~docv:"SECONDS"
          ~doc:"How long to wait for an approval before denying it."))

let adapter_cmd =
  Arg.value
    (Arg.opt (Arg.some Arg.string) None
       (Arg.info [ "adapter-cmd" ] ~docv:"PATH"
          ~doc:"Explicit adapter executable (overrides --adapter)."))

let term =
  Term.(
    const run $ adapter $ port $ workspace $ approval_timeout $ adapter_cmd)

let () =
  let cmd =
    Cmd.v
      (Cmd.info "agentd" ~version:"0.1.0"
         ~doc:"ACP sandbox supervisor with an HTTP/SSE interface.")
      term
  in
  exit (Cmd.eval cmd)
