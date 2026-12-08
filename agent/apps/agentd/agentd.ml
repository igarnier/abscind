(** agentd: the ACP client, HTTP/SSE surface, and adapter supervisor. *)

open Cmdliner

type adapter_kind = Mock | Claude | Vibe

type session_state = Ready | Busy | Closed

type session = {
  id : string;
  cwd : string;
  title : string;
  created_at : float;
  mutable state : session_state;
  client : Acp_client.t;
  stop : unit Eio.Promise.u;
      (* Tells the session's fiber to stop the adapter (see [run_session]). *)
  finished : unit Eio.Promise.t;
      (* Resolved once the adapter is gone and the fiber has ended. *)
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
  claimed_ids : (string, unit) Hashtbl.t;
      (** Every id an adapter's session/new gave, for this agentd's life:
          never two sessions with one id, even after the first is closed
          (A4). It only grows, bounded by the sessions this agentd ever
          creates, each id at most 128 bytes (valid_session_id): no leak
          unless that count is unbounded, which b012894b would track. *)
  approvals : (string, approval) Hashtbl.t;
  adapter_exe : string;
  run_as : Workspace.run_as option;  (** The agent's user (--agent-user). *)
  adapter_name : string;
  approval_timeout : float option;  (** [None]: wait for an answer. *)
  mutable next_approval : int;
  token : string;  (** Never logged. *)
  allowed_hosts : string list;  (** Lowercase host names, without port. *)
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
      match ctx.approval_timeout with
      | None -> Ok (Eio.Promise.await promise)
      | Some seconds ->
          Eio.Time.with_timeout ctx.clock seconds (fun () ->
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

(* The option a decision picks when the client names none. One-off kinds
   come first, so that "allow" never grants more than this one call. *)
let option_for_decision options decision =
  let kinds =
    match decision with
    | `Allow -> [ "allow_once"; "allow_always" ]
    | `Reject -> [ "reject_once"; "reject_always" ]
  in
  List.find_map
    (fun kind ->
      List.find_opt (fun option -> String.equal option.Acp.kind kind) options)
    kinds

(* Answers a pending approval. An explicit [option_id] wins over
   [decision], and must be one of the options offered. Without one, if no
   option fits the decision, the request is answered as cancelled. *)
let resolve_approval ctx id ~decision ~option_id =
  match find_approval ctx id with
  | Error e -> Error (`Not_found e)
  | Ok approval when approval.resolved ->
      Error (`Conflict "approval already resolved")
  | Ok approval -> (
      let chosen =
        match option_id with
        | None -> Ok (option_for_decision approval.options decision)
        | Some wanted -> (
            match
              List.find_opt
                (fun option -> String.equal option.Acp.option_id wanted)
                approval.options
            with
            | Some option -> Ok (Some option)
            | None -> Error (`Bad_request ("unknown optionId: " ^ wanted)))
      in
      match chosen with
      | Error e -> Error e
      | Ok chosen ->
          approval.resolved <- true;
          let selected =
            Option.map (fun option -> option.Acp.option_id) chosen
          in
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
          Ok ())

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

(* The bookkeeping for a session going away: it leaves the table at once, so
   later requests (a second DELETE, a turn) get 404, and its approvals are
   cancelled. False if the session was already closed. *)
let mark_closed ctx session =
  match session.state with
  | Closed -> false
  | Ready | Busy ->
      session.state <- Closed;
      Hashtbl.remove ctx.sessions session.id;
      cancel_approvals ctx session.id;
      true

(* Closes a session: asks the agent to close it, then tells the session's
   fiber to stop the adapter. Does not wait for the adapter to be gone; await
   [session.finished] for that. *)
let close_session ?(fields = []) ctx session =
  if mark_closed ctx session then (
    (match Acp_client.close_session session.client ~session_id:session.id with
    | Ok () | Error Jsonrpc.Peer.Closed -> ()
    | Error error ->
        Logs.warn (fun m ->
            m "session/close failed: %s" (Jsonrpc.Peer.string_of_failure error)));
    (try Eio.Promise.resolve session.stop () with Invalid_argument _ -> ());
    append ctx ~session_id:session.id ~kind:"session_closed" ~fields)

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
  | Terminal_failed { id; _ } -> Jsonrpc.Error.internal_error ~data:(Acp.obj [ ("terminalId", Acp.str id) ]) message
  | Permission_denied _ | Io_error _ | Spawn_failed _ ->
      Jsonrpc.Error.internal_error message

let workspace result = Result.map_error rpc_error result

(* The agent's file and terminal requests, served from the workspace
   (both modes); the rest as a client that offers nothing else. *)
let workspace_handlers ws ~on_update =
  {
    (Acp_client.default_handlers ~on_update) with
    on_read_file =
      (fun ~path ~line ~limit ->
        workspace (Workspace.read_text_file ws ~path ~line ~limit));
    on_write_file =
      (fun ~path ~content -> workspace (Workspace.write_text_file ws ~path ~content));
    on_terminal_create =
      (fun ~command ~args ~env ~cwd ~output_byte_limit ->
        workspace
          (Workspace.create_terminal ws ~command ~args ~env ~cwd ~output_byte_limit));
    on_terminal_output = (fun ~terminal_id -> workspace (Workspace.output ws ~terminal_id));
    on_terminal_wait = (fun ~terminal_id -> workspace (Workspace.wait_for_exit ws ~terminal_id));
    on_terminal_kill = (fun ~terminal_id -> workspace (Workspace.kill ws ~terminal_id));
    on_terminal_release = (fun ~terminal_id -> workspace (Workspace.release ws ~terminal_id));
  }

(* What agentd does for the agent: record its updates, broker its
   permission requests, and serve its file and terminal requests from the
   workspace. An update or a permission request names its session: by
   then Acp_client has checked that it is the adapter's own, the one its
   session/new opened (A4), so it cannot add to another session's log nor
   ask the user under another's name. *)
let client_handlers ctx =
  {
    (workspace_handlers ctx.workspace ~on_update:(fun (update : Acp.session_update) ->
         append ctx ~session_id:update.session_id ~kind:"session_update"
           ~fields:[ ("acpType", `String update.kind); ("update", update.update) ]))
    with
    on_permission = handle_permission ctx;
  }


(* Lines of the adapter's stderr longer than this are cut. *)
let max_stderr_line = 64 * 1024

(* Logs the adapter's stderr, line by line. It reads in chunks rather than
   with [Buf_read.line], so that no line, however long, stops it: the adapter
   would then block on a full pipe. The adapter's output is the agent's
   (900w69ht): each of its lines is one line of agentd's log, under the
   "adapter: " prefix, escaped and bounded (Log_text.shown), so that it
   can neither act on a reader's terminal nor pass for a line of agentd's
   own. A line longer than the bound is logged once, cut, and the rest of
   it, up to its newline, dropped; a line split across reads is joined
   first. *)
let read_stderr ~sw stream =
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let chunk = Cstruct.create 4096 in
      let line = Buffer.create 256 in
      (* Bytes of the current line dropped after its cut. *)
      let dropped = ref 0 in
      let flush () =
        if !dropped > 0 then
          Logs.info (fun m ->
              m "adapter: %s... (cut, %d more bytes)" (Log_text.shown ~max:max_stderr_line (Buffer.contents line)) !dropped)
        else if String.trim (Buffer.contents line) <> "" then
          Logs.info (fun m -> m "adapter: %s" (Log_text.shown ~max:max_stderr_line (Buffer.contents line)));
        Buffer.clear line;
        dropped := 0
      in
      let rec loop () =
        match Eio.Flow.single_read stream chunk with
        | n ->
            for i = 0 to n - 1 do
              match Cstruct.get_char chunk i with
              | '\n' -> flush ()
              | c -> if Buffer.length line >= max_stderr_line then incr dropped else Buffer.add_char line c
            done;
            loop ()
        | exception End_of_file ->
            flush ();
            `Stop_daemon
        | exception (Eio.Io _ as exn) ->
            Logs.warn (fun m ->
                m "adapter stderr: %s" (Log_text.shown ~max:500 (Printexc.to_string exn)));
            `Stop_daemon
      in
      loop ())

(* How long an adapter gets to exit after SIGTERM before it is killed. *)
let adapter_grace = 2.0

(* An adapter runs in a process group of its own, so that what it started
   goes with it (C9). [kill_group] kills the whole group, once: when the
   adapter's exit is observed, or the adapter's switch ends, or (relay
   mode) writing to it stalls. Never again after that, since the group's id
   is the adapter's pid, which may be reused once it is reaped and the
   group is empty. *)
let spawn_adapter ~sw mgr ?run_as ~stdin ~stdout ~stderr args =
  let adapter = Workspace.spawn ~sw mgr ?run_as ~pgid:0 ~stdin ~stdout ~stderr args in
  let pgid = Eio.Process.pid adapter in
  let killed = ref false in
  let kill_group () =
    if not !killed then (
      killed := true;
      try Unix.kill (-pgid) Sys.sigkill with Unix.Unix_error _ -> ())
  in
  (* Released before the adapter itself, which was registered first. *)
  Eio.Switch.on_release sw kill_group;
  (adapter, kill_group)

exception Session_ended

let exit_status_json (status : Eio.Process.exit_status) =
  Acp.terminal_exit_status
    (match status with
    | `Exited code -> Acp.Exited code
    | `Signaled signal -> Acp.Signaled signal)

(* The life of one session, in its own fiber and switch: start the adapter,
   set up the ACP session, report it through [ready], then wait.

   The adapter, its pipes and the fibers reading them all belong to the
   session's switch. However the session ends (closed, adapter exited, or
   failed to start), the switch is left with an exception: that cancels
   whatever still runs in it, and its release kills the adapter if it is
   still there. Nothing that goes wrong in a session reaches [ctx.sw]. *)
let run_session ctx ~cwd ~title ~ready =
  let report result =
    try Eio.Promise.resolve ready result with Invalid_argument _ -> ()
  in
  let finished, set_finished = Eio.Promise.create () in
  let started = ref None in
  Fun.protect ~finally:(fun () -> Eio.Promise.resolve set_finished ())
  @@ fun () ->
  try
    Eio.Switch.run @@ fun sw ->
    let fail message =
      report (Error message);
      raise Session_ended
    in
    let child_in, parent_out = Eio.Process.pipe ~sw ctx.mgr in
    let parent_in, child_out = Eio.Process.pipe ~sw ctx.mgr in
    let parent_err, child_err = Eio.Process.pipe ~sw ctx.mgr in
    let adapter, kill_group =
      spawn_adapter ~sw ctx.mgr ?run_as:ctx.run_as ~stdin:child_in ~stdout:child_out
        ~stderr:child_err [ ctx.adapter_exe ]
    in
    (* The adapter has its own copies of these ends. Closing ours means
       its death gives us an end of file, which fails pending requests
       instead of leaving them waiting forever. *)
    Eio.Flow.close child_in;
    Eio.Flow.close child_out;
    Eio.Flow.close child_err;
    read_stderr ~sw parent_err;
    let client =
      Acp_client.create ~sw ~clock:ctx.clock
        ~input:(Eio.Buf_read.of_flow ~max_size:(8 * 1024 * 1024) parent_in)
        ~write:(fun text -> Eio.Flow.copy_string text parent_out)
        ~handlers:(client_handlers ctx)
    in
    let client_info = Acp.client_info ~name:"agentd" ~version:"0.1.0" in
    (match Acp_client.initialize client ~client_info () with
    | Ok _ -> ()
    | Error error ->
        fail ("initialize failed: " ^ Jsonrpc.Peer.string_of_failure error));
    let id =
      (* The adapter chooses the id. One already given (a live session's,
         or a closed one's whose log remains) is refused, before this
         connection may name it: else this adapter would write into that
         session's log and ask for approvals in its name (A4). *)
      let claim id =
        if Hashtbl.mem ctx.claimed_ids id then (
          Logs.warn (fun m -> m "an adapter answered session/new with %s, an id already given" id);
          false)
        else (
          Hashtbl.replace ctx.claimed_ids id ();
          true)
      in
      match Acp_client.new_session client ~cwd ~claim () with
      | Ok id -> id
      | Error error ->
          fail ("session/new failed: " ^ Jsonrpc.Peer.string_of_failure error)
    in
    let stop, set_stop = Eio.Promise.create () in
    let session =
      {
        id;
        cwd;
        title;
        created_at = now ();
        state = Ready;
        client;
        stop = set_stop;
        finished;
        turns = 0;
      }
    in
    started := Some session;
    Hashtbl.replace ctx.sessions id session;
    append ctx ~session_id:id ~kind:"session_created"
      ~fields:[ ("cwd", `String cwd); ("title", `String title) ];
    report (Ok session);
    (* An adapter that exits on its own takes the session with it. *)
    let exited, set_exited = Eio.Promise.create () in
    Eio.Fiber.fork ~sw (fun () ->
        let status = Eio.Process.await adapter in
        kill_group ();
        Eio.Promise.resolve set_exited ();
        if session.state <> Closed then (
          Logs.warn (fun m -> m "adapter of session %s exited" id);
          append ctx ~session_id:id ~kind:"adapter_exited"
            ~fields:[ ("exitStatus", exit_status_json status) ];
          close_session ctx session));
    (* The connection may end while the adapter lives on: it stopped reading
       and a write timed out, or it closed its output. Such a session can do
       nothing more, so it is closed, which stops the adapter. An adapter
       that exits closes its output too: the fiber above says so then. *)
    Eio.Fiber.fork ~sw (fun () ->
        Jsonrpc.Peer.await_closed (Acp_client.rpc client);
        match
          Eio.Time.with_timeout ctx.clock 1.0 (fun () -> Ok (Eio.Promise.await exited))
        with
        | Ok () -> ()
        | Error `Timeout ->
            if session.state <> Closed then (
              Logs.warn (fun m -> m "lost the connection to the adapter of session %s" id);
              close_session ctx session ~fields:[ ("reason", `String "adapter_lost") ]));
    Eio.Promise.await stop;
    (try Eio.Process.signal adapter Sys.sigterm with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
    ignore
      (Eio.Time.with_timeout ctx.clock adapter_grace (fun () ->
           Ok (Eio.Promise.await exited)));
    raise Session_ended
  with
  | Session_ended -> ()
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn -> (
      let message = Printexc.to_string exn in
      Logs.err (fun m -> m "session failed: %s" message);
      match !started with
      | None -> report (Error ("failed to start adapter: " ^ message))
      | Some session ->
          if mark_closed ctx session then
            append ctx ~session_id:session.id ~kind:"session_closed"
              ~fields:[ ("error", `String message) ])

let create_session ctx ~cwd ~title =
  match Workspace.resolve ctx.workspace cwd with
  | Error e -> Error (Workspace.error_message e)
  | Ok cwd ->
      let ready, set_ready = Eio.Promise.create () in
      Eio.Fiber.fork ~sw:ctx.sw (fun () ->
          run_session ctx ~cwd ~title ~ready:set_ready);
      Eio.Promise.await ready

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
        (* Neither chunked nor sized: the stream ends with the connection. *)
        ("connection", "close");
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
      match read_json body with
      | Error e ->
          `Response (respond_error ~status:`Bad_request ~code:"bad_json" ~message:e)
      | Ok json -> (
          let decision =
            match Acp.string_member "decision" json with
            | None | Some ("deny" | "reject") -> Ok `Reject
            | Some "allow" -> Ok `Allow
            | Some other -> Error ("unknown decision: " ^ other)
          in
          match decision with
          | Error e ->
              `Response
                (respond_error ~status:`Bad_request ~code:"bad_decision" ~message:e)
          | Ok decision -> (
              let option_id = Acp.string_member "optionId" json in
              match resolve_approval ctx id ~decision ~option_id with
              | Ok () ->
                  `Response (respond_json ~status:`OK (`Assoc [ ("ok", `Bool true) ]))
              | Error (`Not_found e) ->
                  `Response (respond_error ~status:`Not_found ~code:"not_found" ~message:e)
              | Error (`Bad_request e) ->
                  `Response
                    (respond_error ~status:`Bad_request ~code:"bad_option" ~message:e)
              | Error (`Conflict e) ->
                  `Response
                    (respond_error ~status:`Conflict ~code:"approval_failed" ~message:e))))
  | _ ->
      `Response
        (respond_error ~status:`Not_found ~code:"not_found"
           ~message:"no such route")

(* Access control, checked before routing. See README "Authentication".

   - [Host] must name an allowed host (any port): a page whose domain has
     been rebound to this address still sends its own domain.
   - [Authorization: Bearer <token>], compared in constant time.
   - A request with a body must declare it as [application/json]: browsers
     send other types (text/plain, forms) cross-origin without asking. *)

let constant_time_equal a b =
  let la = String.length a and lb = String.length b in
  let diff = ref (la lxor lb) in
  for i = 0 to max la lb - 1 do
    let ca = if i < la then Char.code a.[i] else 0 in
    let cb = if i < lb then Char.code b.[i] else 0 in
    diff := !diff lor (ca lxor cb)
  done;
  !diff = 0

(* The host part of a [Host] header: "[::1]:8787" -> "::1",
   "localhost:8787" -> "localhost". *)
let host_name value =
  let value = String.lowercase_ascii (String.trim value) in
  if String.length value > 0 && value.[0] = '[' then
    match String.index_opt value ']' with
    | Some i -> String.sub value 1 (i - 1)
    | None -> value
  else
    match String.index_opt value ':' with
    | Some i -> String.sub value 0 i
    | None -> value

let media_type value =
  let value =
    match String.index_opt value ';' with
    | Some i -> String.sub value 0 i
    | None -> value
  in
  String.lowercase_ascii (String.trim value)

let has_body request =
  match
    ( Http_util.header request "content-length",
      Http_util.header request "transfer-encoding" )
  with
  | _, Some _ -> true
  | Some length, None -> String.trim length <> "0"
  | None, None -> false

let check_access ctx request =
  let open Http_util in
  let allowed_host =
    match header request "host" with
    | Some value -> List.mem (host_name value) ctx.allowed_hosts
    | None -> false
  in
  let authorized =
    match header request "authorization" with
    | Some value ->
        let prefix = "Bearer " in
        let lp = String.length prefix in
        String.length value > lp
        && String.lowercase_ascii (String.sub value 0 lp)
           = String.lowercase_ascii prefix
        && constant_time_equal
             (String.trim (String.sub value lp (String.length value - lp)))
             ctx.token
    | None -> false
  in
  if not allowed_host then
    Error
      (respond_error ~status:`Forbidden ~code:"forbidden_host"
         ~message:"Host header not allowed")
  else if not authorized then
    Error
      (Cohttp_eio.Server.respond_string ~status:`Unauthorized
         ~headers:
           (Http.Header.of_list
              [
                ("content-type", "application/json");
                ("www-authenticate", "Bearer");
              ])
         ~body:
           {|{"error":{"code":"unauthorized","message":"missing or invalid bearer token"}}|}
         ())
  else if
    has_body request
    && Option.map media_type (header request "content-type")
       <> Some "application/json"
  then
    Error
      (respond_error ~status:`Unsupported_media_type ~code:"bad_content_type"
         ~message:"request bodies must be application/json")
  else Ok ()

let make_server ctx =
  let callback _conn request body =
    match check_access ctx request with
    | Error response -> `Response response
    | Ok () -> handle_request ctx request body
  in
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

(* A directory of agentd's own for a socket: made here, or left by an earlier
   run of agentd (a container started again). Anything else there (a link,
   another user's directory) is refused, not taken over (S9). *)
let own_dir path perm =
  match
    mkdir_p (Filename.dirname path);
    (try Unix.mkdir path perm with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
    let st = Unix.lstat path in
    if st.st_kind = Unix.S_DIR && st.st_uid = Unix.geteuid () then (
      (* Whatever the umask, or the earlier mode. *)
      Unix.chmod path perm;
      true)
    else false
  with
  | true -> Ok ()
  | false -> Error (path ^ " exists and is not a directory of agentd's own user")
  | exception Unix.Unix_error (e, _, _) -> Error (path ^ ": " ^ Unix.error_message e)

let resolve_adapter ~kind ~adapter_cmd =
  match adapter_cmd with
  | Some path -> path
  | None ->
      let name =
        match kind with Mock -> "mock_adapter" | Claude -> "claude_adapter" | Vibe -> "vibe-acp"
      in
      let candidate =
        Filename.concat (Filename.dirname Sys.executable_name)
          ("../" ^ name ^ "/" ^ name ^ ".exe")
      in
      if Sys.file_exists candidate then candidate else name

exception Shutdown

(* With --agent-user, fs/* go through [agentd fs], run as the agent: agentd
   never writes into the agent's tree with its own rights (a path it
   creates there, chowned afterwards, could be swapped for a symlink). *)
let fs_helper = function
  | None -> None
  | Some _ ->
      let self = try Unix.realpath Sys.executable_name with Unix.Unix_error _ -> Sys.executable_name in
      Some [ self; "fs" ]

(* agentd fs read|write --root R --path P: one file operation, confined to
   R as everywhere else; the content on stdin (write) or in the answer
   (read), one JSON line: {"ok": ...} or {"error": ...}. *)
let run_fs op root path line limit =
  let answer json = print_endline (Yojson.Safe.to_string json) in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  match
    Workspace.create ~sw ~fs:(Eio.Stdenv.fs env) ~mgr:(Eio.Stdenv.process_mgr env) ~root
      ~output_limit:1024 ()
  with
  | exception (Unix.Unix_error _ | Eio.Io _) ->
      answer (`Assoc [ ("error", Workspace.error_to_json (Workspace.Not_found root)) ])
  | ws -> (
      let result =
        match op with
        | `Read -> Result.map (fun s -> `String s) (Workspace.read_text_file ws ~path ~line ~limit)
        | `Write ->
            let content = Eio.Buf_read.(of_flow ~max_size:(256 * 1024 * 1024) (Eio.Stdenv.stdin env) |> take_all) in
            Result.map (fun () -> `Null) (Workspace.write_text_file ws ~path ~content)
      in
      match result with
      | Ok v -> answer (`Assoc [ ("ok", v) ])
      | Error e -> answer (`Assoc [ ("error", Workspace.error_to_json e) ]))

let min_token_length = 16

(* The token file's first line, without surrounding whitespace. *)
let read_token path =
  match In_channel.with_open_bin path In_channel.input_all with
  | exception Sys_error message -> Error message
  | text -> (
      let token =
        String.trim
          (match String.index_opt text '\n' with
          | Some i -> String.sub text 0 i
          | None -> text)
      in
      if String.length token < min_token_length then
        Error
          (Printf.sprintf "%s: the token must be at least %d characters" path
             min_token_length)
      else
        match Unix.stat path with
        | { Unix.st_perm; _ } when st_perm land 0o077 <> 0 ->
            Logs.warn (fun m ->
                m "%s is readable by other users (mode %o); use 0400 or 0600"
                  path st_perm);
            Ok token
        | _ -> Ok token
        | exception Unix.Unix_error _ -> Ok token)

let run_server env kind host port workspace_root approval_timeout adapter_cmd
    ~token ~allowed_hosts ~max_connections ~run_as =
  Eio.Switch.run @@ fun sw ->
  mkdir_p workspace_root;
  let fs = Eio.Stdenv.fs env in
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let net = Eio.Stdenv.net env in
  let workspace =
    Workspace.create ?run_as ?fs_helper:(fs_helper run_as) ~sw ~fs ~mgr ~root:workspace_root
      ~output_limit:(1024 * 1024) ()
  in
  let eventlog = Eventlog.create () in
  let adapter_exe = resolve_adapter ~kind ~adapter_cmd in
  let adapter_name =
    match kind with Mock -> "mock" | Claude -> "claude" | Vibe -> "vibe"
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
      claimed_ids = Hashtbl.create 8;
      approvals = Hashtbl.create 8;
      adapter_exe;
      run_as;
      adapter_name;
      approval_timeout;
      next_approval = 1;
      token;
      allowed_hosts;
    }
  in
  let socket =
    Eio.Net.listen ~sw ~backlog:64 ~reuse_addr:true net
      (`Tcp (Eio_unix.Net.Ipaddr.of_unix host, port))
  in
  let actual_port =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, p) -> p
    | _ -> port
  in
  Printf.printf "AGENTD_READY {\"port\":%d}\n%!" actual_port;
  Logs.info (fun m ->
      m "agentd listening on %s port %d" (Unix.string_of_inet_addr host)
        actual_port);
  (* A signal handler may run in the middle of anything, so it only records
     the signal and wakes the main fiber, which does the shutdown. *)
  let stopping = ref false in
  let stop_requested = Eio.Condition.create () in
  let on_signal _ =
    stopping := true;
    Eio.Condition.broadcast stop_requested
  in
  Sys.set_signal Sys.sigterm (Sys.Signal_handle on_signal);
  Sys.set_signal Sys.sigint (Sys.Signal_handle on_signal);
  let server = make_server ctx in
  (* Not [Server.run ~stop]: that waits for open connections to finish, and
     an event stream never does. Leaving [Fiber.first] cancels the server
     and its connections instead. *)
  Eio.Fiber.first
    (fun () ->
      Cohttp_eio.Server.run ~max_connections
        ~on_error:(fun exn ->
          Logs.err (fun m -> m "server error: %s" (Log_text.shown ~max:500 (Printexc.to_string exn))))
        socket server)
    (fun () ->
      Eio.Condition.loop_no_mutex stop_requested (fun () ->
          if !stopping then Some () else None);
      Logs.info (fun m -> m "stop requested; stopping the server"));
  Logs.info (fun m -> m "shutting down");
  (* [ctx.sessions] holds the sessions not yet closing: one another closer
     (a DELETE, a lost adapter) has already taken out of it is not awaited
     here and gets no further grace. Its adapter's process group is killed
     when the switch is released. *)
  let sessions = Hashtbl.fold (fun _ session acc -> session :: acc) ctx.sessions [] in
  Eio.Fiber.List.iter
    (fun session ->
      close_session ctx session;
      Eio.Promise.await session.finished)
    sessions;
  Workspace.close_all ctx.workspace;
  (* Cancel whatever is left, such as readers of a terminal's output kept
     open by its own children; the switch's release then kills any process
     still running. *)
  raise Shutdown

(* --- MCP over ACP, for an agent without it --------------------------------

   The host declares MCP servers of type [acp] (the RFD "MCP over ACP"):
   their messages travel over the ACP connection as [mcp/message], in the
   MCP revision the RFD requires (2026-07-28, stateless). An agent that
   cannot take such servers (Claude Code) gets, for each, a stdio server
   to run instead: [agentd mcp-relay --server ID], the bridge. It speaks
   the agent's MCP (today's, with its initialize handshake), translates it
   to 2026-07-28, and reaches agentd through a second socket in the
   container (the bridge socket), where agentd sends each message to the
   host as a request of its own (Relay.request_host). Nothing is
   translated toward the host: it sees exactly the RFD.

   The bridge socket accepts only serverIds the host has declared: a
   bridge can do nothing the agent could not already ask the host for. *)

let mcp_revision = "2026-07-28"

(* The MCP revisions the bridge offers the agent (in its initialize). *)
let legacy_revisions = [ "2025-11-25"; "2025-06-18"; "2025-03-26"; "2024-11-05" ]

let json_member k = function `Assoc l -> List.assoc_opt k l | _ -> None

(* One bridge connection on the bridge socket. Lines from the bridge:
   [{"id": n, "method": "mcp/message", "params": {...}}] or
   [{"method": "$/cancel_request", "params": {"requestId": n}}]; answers:
   [{"id": n, "result": r}] or [{"id": n, "error": e}]. *)
let serve_bridge ~clock relay flow =
  let r = Eio.Buf_read.of_flow ~max_size:(64 * 1024 * 1024) flow in
  (* Answers go a line at a time, cancellably, with a deadline on each
     piece (yayq552c). A bridge that takes nothing for 30 s, or after a
     line was cut off, is closed: shut down, so the loop below ends with
     it, and its requests in flight are abandoned, as when it goes. *)
  let writer = Jsonrpc.Line_writer.create ~clock (fun text -> Eio.Flow.copy_string text flow) in
  let write json =
    let line = Yojson.Safe.to_string json ^ "\n" in
    match Jsonrpc.Line_writer.write writer line with
    | () -> ()
    | exception (Jsonrpc.Stalled | Jsonrpc.Line_writer.Broken) ->
        Logs.warn (fun m -> m "an MCP bridge took nothing of agentd's answers for 30 s, or holds half a line: closed");
        (try Eio.Flow.shutdown flow `All with Eio.Io _ -> ())
  in
  let first = try Some (Yojson.Safe.from_string (Eio.Buf_read.line r)) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> None in
  match Option.bind first (json_member "mcp") |> Option.map (json_member "serverId") with
  | Some (Some (`String server_id)) when Relay.mcp_server_declared relay server_id ->
      write (`Assoc [ ("ok", `Bool true) ]);
      let outer = Hashtbl.create 8 in
      (* The bridge gone, its requests still in flight are abandoned. *)
      (try
      Eio.Switch.run @@ fun sw ->
      let rec loop () =
        match Yojson.Safe.from_string (Eio.Buf_read.line r) with
        | exception Yojson.Json_error _ -> loop ()
        | msg ->
            (match (json_member "id" msg, json_member "method" msg, json_member "params" msg) with
            | Some id, Some (`String "mcp/message"), Some params
              when json_member "serverId" params = Some (`String server_id) ->
                Eio.Fiber.fork ~sw (fun () ->
                    let key = Yojson.Safe.to_string id in
                    let answer =
                      Relay.request_host relay ~method_:"mcp/message" params
                        ~on_id:(fun o -> Hashtbl.replace outer key o)
                    in
                    Hashtbl.remove outer key;
                    try
                      write
                        (`Assoc
                          [ ("id", id); (match answer with Ok x -> ("result", x) | Error e -> ("error", e)) ])
                    with Eio.Io _ -> ())
            | Some id, _, _ ->
                write
                  (`Assoc
                    [
                      ("id", id);
                      ("error", `Assoc [ ("code", `Int (-32602)); ("message", `String "not an mcp/message for this server") ]);
                    ])
            | None, Some (`String "$/cancel_request"), Some params -> (
                match Option.bind (json_member "requestId" params) (fun i -> Hashtbl.find_opt outer (Yojson.Safe.to_string i)) with
                | Some o -> Relay.notify_host relay ~method_:"$/cancel_request" (`Assoc [ ("requestId", o) ])
                | None -> ())
            | _ -> ());
            loop ()
      in
      (try loop () with End_of_file | Eio.Io _ -> ());
      Eio.Switch.fail sw Exit
      with Exit -> ())
  | _ -> (
      try
        write
          (`Assoc [ ("error", `Assoc [ ("message", `String "the first line must name a declared serverId") ]) ])
      with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ())

(* agentd mcp-relay: the bridge, run by the agent as a stdio MCP server. *)
let run_mcp_relay server_id socket_path =
  Logs.set_reporter (Log_text.reporter ());
  Logs.set_level (Some Logs.Warning);
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let stdout = Eio.Stdenv.stdout env in
  let clock = Eio.Stdenv.clock env in
  (* Both directions go a line at a time, cancellably, with a deadline on
     each piece (yayq552c). If either side takes nothing for 30 s (or a
     line was cut off), the bridge can do nothing more: it says on stderr
     which side stopped reading, and exits. The agent then sees its MCP
     server gone, as when agentd goes. *)
  let line_writer ~who write =
    let w = Jsonrpc.Line_writer.create ~clock write in
    fun json ->
      match Jsonrpc.Line_writer.write w (Yojson.Safe.to_string json ^ "\n") with
      | () -> ()
      | exception (Jsonrpc.Stalled | Jsonrpc.Line_writer.Broken) ->
          prerr_endline
            ("agentd mcp-relay: " ^ who ^ " took nothing of what the bridge wrote for 30 s, or a line was cut off: exiting");
          exit 1
  in
  let to_agent = line_writer ~who:"the agent (reading this MCP server's stdout)" (fun text -> Eio.Flow.copy_string text stdout) in
  let reply id result = to_agent (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ]) in
  let fail id code message =
    to_agent
      (`Assoc
        [
          ("jsonrpc", `String "2.0");
          ("id", id);
          ("error", `Assoc [ ("code", `Int code); ("message", `String message) ]);
        ])
  in
  let flow =
    try Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Unix socket_path)
    with Eio.Io _ ->
      prerr_endline ("agentd mcp-relay: cannot connect to " ^ socket_path);
      exit 1
  in
  let from_agentd = Eio.Buf_read.of_flow ~max_size:(64 * 1024 * 1024) flow in
  let to_agentd = line_writer ~who:("agentd (its bridge socket, " ^ socket_path ^ ")") (fun text -> Eio.Flow.copy_string text flow) in
  to_agentd (`Assoc [ ("mcp", `Assoc [ ("serverId", `String server_id) ]) ]);
  (match Yojson.Safe.from_string (Eio.Buf_read.line from_agentd) with
  | `Assoc (("ok", _) :: _) -> ()
  | other ->
      prerr_endline ("agentd mcp-relay: refused: " ^ Yojson.Safe.to_string other);
      exit 1
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception _ ->
      prerr_endline "agentd mcp-relay: no answer from agentd";
      exit 1);
  (* Requests to agentd, by our id. *)
  let pending : (int, (Yojson.Safe.t, Yojson.Safe.t) result Eio.Promise.u) Hashtbl.t = Hashtbl.create 8 in
  let next = ref 0 in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      (try
         while true do
           let msg = Yojson.Safe.from_string (Eio.Buf_read.line from_agentd) in
           match json_member "id" msg with
           | Some (`Int n) -> (
               match Hashtbl.find_opt pending n with
               | Some u ->
                   Hashtbl.remove pending n;
                   Eio.Promise.resolve u
                     (match (json_member "result" msg, json_member "error" msg) with
                     | Some r, _ -> Ok r
                     | None, Some e -> Error e
                     | None, None -> Error (`Assoc [ ("message", `String "empty answer") ]))
               | None -> ())
           | _ -> ()
         done
       with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
      (* agentd is gone: so is the host's side of every server. *)
      Hashtbl.iter (fun _ u -> Eio.Promise.resolve u (Error (`Assoc [ ("message", `String "agentd went away") ]))) pending;
      exit 0);
  (* One mcp/message, with its MCP request id (and our id, for a cancel).
     requestIds are unique in the channel, not only in this process: a
     channel may see several bridges for one server (Claude restarting it,
     a session/load), and hosts may key idempotency on the requestId. *)
  let in_flight : (string, int) Hashtbl.t = Hashtbl.create 8 in
  let bridge_id = Acp.uuid () in
  let carry ?agent_id ~meta meth params =
    incr next;
    let n = !next in
    let promise, u = Eio.Promise.create () in
    Hashtbl.replace pending n u;
    Option.iter (fun a -> Hashtbl.replace in_flight (Yojson.Safe.to_string a) n) agent_id;
    let params =
      match params with
      | `Assoc l -> `Assoc (("_meta", meta) :: List.remove_assoc "_meta" l)
      | _ -> `Assoc [ ("_meta", meta) ]
    in
    to_agentd
      (`Assoc
        [
          ("id", `Int n);
          ("method", `String "mcp/message");
          ( "params",
            `Assoc
              [
                ("serverId", `String server_id);
                ("requestId", `String (Printf.sprintf "bridge-%s-%d" bridge_id n));
                ("method", `String meth);
                ("params", params);
              ] );
        ]);
    let outcome = Eio.Promise.await promise in
    Option.iter (fun a -> Hashtbl.remove in_flight (Yojson.Safe.to_string a)) agent_id;
    outcome
  in
  (* The RFD's carrier: an inner result or an inner MCP error; an outer
     error is the binding's. *)
  let unwrap = function
    | Ok outer -> (
        match (json_member "result" outer, json_member "error" outer) with
        | Some inner, _ -> Ok inner
        | None, Some e -> Error e
        | None, None -> Error (`Assoc [ ("code", `Int (-32603)); ("message", `String "empty MCP outcome") ]))
    | Error e ->
        let code = match json_member "code" e with Some (`Int c) -> c | _ -> -32603 in
        let message = match json_member "message" e with Some (`String m) -> m | _ -> "MCP over ACP failed" in
        Error (`Assoc [ ("code", `Int code); ("message", `String ("MCP over ACP: " ^ message)) ])
  in
  (* What the agent said at initialize, sent along with every request. *)
  let meta = ref (`Assoc []) in
  let set_meta params =
    meta :=
      `Assoc
        ([
           ("io.modelcontextprotocol/protocolVersion", `String mcp_revision);
           ( "io.modelcontextprotocol/clientCapabilities",
             Option.value (json_member "capabilities" params) ~default:(`Assoc []) );
         ]
        @
        match json_member "clientInfo" params with
        | Some ci -> [ ("io.modelcontextprotocol/clientInfo", ci) ]
        | None -> [])
  in
  let strip result =
    match result with
    | `Assoc l -> `Assoc (List.filter (fun (k, _) -> not (List.mem k [ "resultType"; "ttlMs"; "cacheScope" ])) l)
    | other -> other
  in
  let handle msg =
    let params = Option.value (json_member "params" msg) ~default:(`Assoc []) in
    match (json_member "id" msg, json_member "method" msg) with
    | Some id, Some (`String "initialize") -> (
        set_meta params;
        let revision =
          match json_member "protocolVersion" params with
          | Some (`String v) when List.mem v legacy_revisions -> v
          | _ -> List.hd legacy_revisions
        in
        match unwrap (carry ~meta:!meta "server/discover" (`Assoc [])) with
        | Ok d ->
            let caps = Option.value (json_member "capabilities" d) ~default:(`Assoc []) in
            (* What a stateless server offers, without what needs a session
               (change notifications, subscriptions, logging). *)
            let caps =
              `Assoc
                (List.filter_map
                   (fun k -> Option.map (fun _ -> (k, `Assoc [])) (json_member k caps))
                   [ "tools"; "resources"; "prompts"; "completions" ])
            in
            let server_info =
              match Option.bind (json_member "_meta" d) (json_member "io.modelcontextprotocol/serverInfo") with
              | Some si -> si
              | None -> `Assoc [ ("name", `String server_id); ("version", `String "unknown") ]
            in
            reply id
              (`Assoc
                ([ ("protocolVersion", `String revision); ("capabilities", caps); ("serverInfo", server_info) ]
                @ match json_member "instructions" d with Some i -> [ ("instructions", i) ] | None -> []))
        | Error e -> to_agent (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("error", e) ]))
    | Some id, Some (`String "ping") -> reply id (`Assoc [])
    | Some id, Some (`String ("logging/setLevel" | "resources/subscribe" | "resources/unsubscribe" as m)) ->
        fail id (-32601) (m ^ " is not offered over MCP over ACP")
    | Some id, Some (`String m) -> (
        match unwrap (carry ~agent_id:id ~meta:!meta m params) with
        | Ok inner when json_member "resultType" inner = Some (`String "input_required") ->
            fail id (-32603) "the server asks for input mid-request, which this bridge does not support yet"
        | Ok inner -> reply id (strip inner)
        | Error e -> to_agent (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("error", e) ]))
    | None, Some (`String "notifications/cancelled") -> (
        match Option.bind (json_member "requestId" params) (fun i -> Hashtbl.find_opt in_flight (Yojson.Safe.to_string i)) with
        | Some n -> to_agentd (`Assoc [ ("method", `String "$/cancel_request"); ("params", `Assoc [ ("requestId", `Int n) ]) ])
        | None -> ())
    | _ -> () (* notifications/initialized and the like: nothing to carry *)
  in
  let stdin = Eio.Buf_read.of_flow ~max_size:(64 * 1024 * 1024) (Eio.Stdenv.stdin env) in
  try
    while true do
      match Yojson.Safe.from_string (Eio.Buf_read.line stdin) with
      | exception Yojson.Json_error _ -> ()
      | msg -> Eio.Fiber.fork ~sw (fun () -> try handle msg with Eio.Io _ -> ())
    done
  with
  | End_of_file -> exit 0
  | Eio.Buf_read.Buffer_limit_exceeded ->
      prerr_endline "agentd mcp-relay: the agent sent a line over 64 MiB: exiting";
      exit 1

(* --- Relay mode -------------------------------------------------------------

   In relay mode (agentd relay), the ACP client is a host outside the
   sandbox, and agentd relays between it and the agent (see the Relay
   library: the envelope, replay, epochs, and the file and terminal
   requests agentd serves itself).

   How a host reaches agentd. agentd listens on a Unix socket inside the
   container, in the container's own filesystem: no network listener, no
   published port, and no mount. The control plane reaches it by running
   [podman exec -i SANDBOX agentd attach], a second process in the
   container that connects to the socket and copies bytes between it and
   its stdin and stdout, which Podman carries to the control plane. Why
   this rather than:

   - A socket in a host directory mounted into the container: that works
     where host and container share a kernel (Linux), but not with podman
     machine (macOS), where the container runs in a VM. A Unix socket is a
     kernel object, and the Mac cannot connect to a socket created by the
     VM's kernel through the file share. [podman exec] goes over the
     connection Podman already has into the VM, so it works the same on
     both.
   - agentd's own stdin and stdout (podman attach): they form one stream
     for the container's life, with no notion of a connection. agentd must
     see each attach begin (to send its hello and the replay from that
     host's position) and end; a host dropped mid-line would leave half a
     frame for the next one; several attached clients could not be told
     apart (one host at a time, a stale epoch refused); and the main
     stdout is the container's log, which would then hold the whole
     protocol. A socket gives each attach its own connection, which starts
     and ends with the exec.

   On a connection, the client's first line is
   [{"attach": {"token": T, "epoch": N, "after": S?, "channel": C?}}]. The
   token is agentd's (as for the HTTP API); once users are separate, it is
   what keeps the agent from attaching to itself. agentd answers with the
   hello frame, then frames, or with [{"error": {"status": 409|401|400,
   "message": M}}] and closes. *)

exception Relay_exit of int

(* --agent-user: the agent's processes run as that user. agentd then drops
   all its own supplementary groups, so that the agent inherits none:
   Eio's spawn sets the uid and gid only, so whatever agentd keeps, the
   agent has (keeping agentd's gid, 0, gave the agent root's group: S2).
   This also drops the groups /etc/group gives the agent's user (none in
   abscind's image); should an image need them, call Unix.initgroups for
   that user here, never keep agentd's own. agentd needs CAP_SETUID and
   CAP_SETGID to start them. *)
let agent_user = function
  | None -> Ok None
  | Some name -> (
      match Workspace.run_as_of_name name with
      | Error e -> Error e
      | Ok r -> (
          match Unix.setgroups [||] with
          | () -> Ok (Some r)
          | exception Unix.Unix_error (e, _, _) ->
              Error
                (Printf.sprintf "--agent-user %s: dropping supplementary groups: %s (agentd needs CAP_SETUID and CAP_SETGID)"
                   name (Unix.error_message e))))

let error_line status message =
  Yojson.Safe.to_string
    (`Assoc [ ("error", `Assoc [ ("status", `Int status); ("message", `String message) ]) ])
  ^ "\n"

(* --- What the agent is doing, for the status answer (pt6w50dr) ----------

   Its turn (the relay's), its ACP terminals (the Workspace's), and its
   foreign processes: those in the container that are neither its own
   (the adapter, and the kind's helpers under it) nor the container's or
   its clients' machinery (Busy). Read from /proc: stat and cmdline, which
   are world-readable, never exe, which agentd (root without
   CAP_SYS_PTRACE) cannot read for the agent's uid. *)

external peer_pid : Unix.file_descr -> int = "abscind_peer_pid" [@@noalloc]

(* The pid of a client of agentd's socket, when the kernel says it. *)
let client_pid flow =
  match Eio_unix.Resource.fd_opt flow with
  | None -> None
  | Some fd -> (
      match Eio_unix.Fd.use_exn "peer_pid" fd peer_pid with
      | pid when pid > 0 -> Some pid
      | _ -> None
      | exception Eio.Io _ -> None)

(* The agent's resident names besides its adapter: the processes it keeps
   between turns, measured with each (smoke runs). [agentd] is the MCP
   bridges ([agentd mcp-relay]) the agent runs for its host's servers.
   - claude, measured 2026-11-28 (claude_smoke.sh, Claude Code 2.1.325),
     idle after a turn, the host gone: under the adapter
     (/opt/agent/bin/claude_adapter), [claude]
     (/opt/agent/bin/claude -p --input-format stream-json …) and, under
     it, [agentd] (/opt/agent/bin/agentd mcp-relay --server smoke:1 …);
     nothing else; busy false, foreign [].
   - vibe: not measured yet (vibe_smoke.sh, task bxk8544z); [agentd] for
     the bridges only, so anything else Vibe keeps reads busy.
   - mock: spawns nothing but the bridges. *)
let helpers = function Claude -> [ "claude"; "agentd" ] | Vibe | Mock -> [ "agentd" ]

let proc_pids () = Sys.readdir "/proc" |> Array.to_list |> List.filter_map int_of_string_opt

let read_proc pid : Busy.entry =
  let file name = In_channel.with_open_bin (Printf.sprintf "/proc/%d/%s" pid name) In_channel.input_all in
  match (file "stat", file "cmdline") with
  | exception Sys_error _ -> Unreadable pid
  | stat, cmdline -> (
      match Busy.parse_stat stat with
      | Some (ppid, state, comm) ->
          Read { pid; ppid; zombie = state = 'Z' || state = 'X'; name = Busy.name_of_cmdline ~cmdline ~comm }
      | None -> Unreadable pid)

(* The status answer's activity fields. Not settled (or /proc unreadable):
   [settled: false], which the control plane reads as "cannot tell". *)
let activity ~kind ~ws ~adapter ~clients () =
  let roles = { Busy.self = Unix.getpid (); clients = clients (); adapter = adapter (); helpers = helpers kind } in
  let terminals = ("terminals", `Int (Workspace.running_terminals ws)) in
  let unsettled = [ terminals; ("settled", `Bool false) ] in
  match Busy.scan roles ~list:proc_pids ~read:read_proc with
  | exception Sys_error _ -> unsettled
  | Unsettled -> unsettled
  | Settled foreign ->
      let n = List.length foreign in
      if n > 20 then Logs.info (fun m -> m "status: %d foreign processes, the first 20 shown" n);
      let shown =
        List.filteri (fun i _ -> i < 20) foreign
        |> List.map (function
             | Busy.Read p -> `Assoc [ ("pid", `Int p.pid); ("ppid", `Int p.ppid); ("name", `String p.name) ]
             | Unreadable pid -> `Assoc [ ("pid", `Int pid); ("unreadable", `Bool true) ])
      in
      [ terminals; ("settled", `Bool true); ("processes", `Int n); ("foreign", `List shown) ]

(* One attach connection, from its first line to its end. *)
let serve_attach relay ~token ~activity flow =
  let r = Eio.Buf_read.of_flow ~max_size:(16 * 1024 * 1024) flow in
  let write text = Eio.Flow.copy_string text flow in
  let fail status message = try write (error_line status message) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> () in
  let request =
    match Yojson.Safe.from_string (Eio.Buf_read.line r) with
    | `Assoc [ ("attach", (`Assoc _ as a)) ] -> Some (`Attach a)
    | `Assoc [ ("status", (`Assoc _ as a)) ] -> Some (`Status a)
    | _ -> None
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception _ -> None
  in
  match request with
  | None -> fail 400 "the first line must be {\"attach\": {...}} or {\"status\": {...}}"
  | Some (`Status a) -> (
      (* The channel's state, for the control plane (export and suspend
         are refused during a turn). *)
      match a with
      | `Assoc l when (match List.assoc_opt "token" l with Some (`String t) -> constant_time_equal t token | _ -> false) ->
          (* The relay first, then the processes: a turn that ends in
             between, leaving a process behind, shows as the turn or as the
             process. The other way round it could show as neither. *)
          let relay = Relay.snapshot relay in
          let activity = activity () in
          write
            (Yojson.Safe.to_string
               (`Assoc
                 [
                   ( "status",
                     `Assoc
                       ([
                          ("channel", `String relay.channel);
                          ("turnInProgress", `Bool (relay.prompts <> []));
                          ("prompts", `List relay.prompts);
                          ("lastSeq", `Int relay.last_seq);
                        ]
                       @ activity) );
                 ])
            ^ "\n")
      | _ -> fail 401 "wrong token")
  | Some (`Attach a) -> (
      let member k = match a with `Assoc l -> List.assoc_opt k l | _ -> None in
      match (member "token", member "epoch", member "after", member "channel") with
      | Some (`String t), _, _, _ when not (constant_time_equal t token) -> fail 401 "wrong token"
      | Some (`String _), Some (`Int epoch), ((None | Some `Null | Some (`Int _)) as after),
        ((None | Some `Null | Some (`String _)) as channel)
        when epoch >= 0 -> (
          let after = match after with Some (`Int n) -> Some n | _ -> None in
          let channel = match channel with Some (`String c) -> Some c | _ -> None in
          match Relay.attach relay ~epoch ~after ~channel with
          | Error (Relay.Stale_epoch highest) ->
              fail 409 (Printf.sprintf "epoch %d is stale: %d has attached" epoch highest)
          | Ok conn ->
              Logs.info (fun m -> m "host attached (epoch %d)" epoch);
              let to_host () =
                let rec loop () =
                  match Relay.next_frame conn with
                  | Some frame ->
                      write (frame ^ "\n");
                      loop ()
                  | None -> ()
                in
                loop ()
              in
              let from_host () =
                let rec loop () =
                  Relay.from_host relay conn (Eio.Buf_read.line r);
                  loop ()
                in
                try loop () with End_of_file -> ()
              in
              Fun.protect
                ~finally:(fun () ->
                  Relay.detach relay conn;
                  Logs.info (fun m -> m "host detached (epoch %d)" epoch))
                (fun () ->
                  try Eio.Fiber.first to_host from_host with Eio.Io _ | End_of_file -> ()))
      | _ -> fail 400 "attach needs a token and an epoch (and optionally after, channel)")

let status_code = function `Exited c -> c | `Signaled s -> 128 + abs s

let run_relay env ~kind ~adapter_cmd ~workspace_root ~token ~socket_path ~mcp_socket ~linger ~write_timeout ~run_as =
  Eio.Switch.run @@ fun sw ->
  mkdir_p workspace_root;
  let fs = Eio.Stdenv.fs env in
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let ws =
    Workspace.create ?run_as ?fs_helper:(fs_helper run_as) ~sw ~fs ~mgr ~root:workspace_root
      ~output_limit:(1024 * 1024) ()
  in
  (* The sockets, before any process of the agent's runs (S9), in directories
     of agentd's own ([relay]). Close-on-exec, as all of Eio's: the agent does
     not inherit them. The attach socket is for agentd's user only. *)
  let listen ~backlog path perm =
    (try Unix.unlink path with Unix.Unix_error _ -> ());
    let socket = Eio.Net.listen ~sw ~backlog (Eio.Stdenv.net env) (`Unix path) in
    Unix.chmod path perm;
    socket
  in
  let socket = listen ~backlog:8 socket_path 0o600 in
  (* The bridges run as the agent: it may connect (0666), but neither
     replace the socket nor its directory, which stay ours (0755). The
     socket only admits declared serverIds anyway. *)
  let bridges = listen ~backlog:16 mcp_socket (if run_as = None then 0o600 else 0o666) in
  (* The agent. The Claude adapter must not restart Claude behind the
     host's back: the host sees the agent go, with its status. *)
  let args =
    resolve_adapter ~kind ~adapter_cmd
    :: (match kind with Claude -> [ "--no-restart" ] | Mock | Vibe -> [])
  in
  let child_in, parent_out = Eio.Process.pipe ~sw mgr in
  let parent_in, child_out = Eio.Process.pipe ~sw mgr in
  let parent_err, child_err = Eio.Process.pipe ~sw mgr in
  let adapter, kill_group = spawn_adapter ~sw mgr ?run_as ~stdin:child_in ~stdout:child_out ~stderr:child_err args in
  Eio.Flow.close child_in;
  Eio.Flow.close child_out;
  Eio.Flow.close child_err;
  read_stderr ~sw parent_err;
  let channel = Acp.uuid () in
  (* This executable, for the bridges the agent will run. *)
  let self = try Unix.realpath Sys.executable_name with Unix.Unix_error _ -> Sys.executable_name in
  let relay =
    Relay.create ~write_timeout ~sw ~clock ~channel
      ~to_agent:(fun line -> Eio.Flow.copy_string line parent_out)
      (* The agent stopped reading (or its input broke): it is stopped, and
         its exit, by SIGKILL, ends the channel as any other exit does. *)
      ~on_write_failed:(fun reason ->
        Logs.err (fun m -> m "the agent does not read its input (%s); stopping it" reason);
        kill_group ())
      ~serve:(Acp_client.serve (workspace_handlers ws ~on_update:ignore))
      ~bridge:
        (Some
           (fun ~name ~server_id ->
             (* A stdio MCP server, as ACP describes one. *)
             `Assoc
               [
                 ("name", `String name);
                 ("command", `String self);
                 ( "args",
                   `List (List.map (fun a -> `String a) [ "mcp-relay"; "--server"; server_id; "--mcp-socket"; mcp_socket ]) );
                 ("env", `List []);
               ]))
      ()
  in
  (* The clients connected to the socket, by connection: their pids are
     not the agent's work (Busy). *)
  let clients = Hashtbl.create 4 and next_client = ref 0 in
  (* The adapter's pid while it runs: once awaited, the pid may be
     another process's. *)
  let adapter_pid = ref (Some (Eio.Process.pid adapter)) in
  let activity =
    activity ~kind ~ws
      ~adapter:(fun () -> !adapter_pid)
      ~clients:(fun () -> Hashtbl.fold (fun _ pid acc -> pid :: acc) clients [])
  in
  Printf.printf "AGENTD_READY %s\n%!"
    (Yojson.Safe.to_string (`Assoc [ ("socket", `String socket_path); ("channel", `String channel) ]));
  Logs.info (fun m -> m "relay mode: channel %s, attach socket %s" channel socket_path);
  let stopping = ref false in
  let stop_requested = Eio.Condition.create () in
  let on_signal _ =
    stopping := true;
    Eio.Condition.broadcast stop_requested
  in
  Sys.set_signal Sys.sigterm (Sys.Signal_handle on_signal);
  Sys.set_signal Sys.sigint (Sys.Signal_handle on_signal);
  (* The agent's output, then its end: the channel ends with its status;
     agentd stays [linger] seconds for a host to learn it, or less if one
     has, then exits with that status. *)
  let agent () =
    let reader = Eio.Buf_read.of_flow ~max_size:(64 * 1024 * 1024) parent_in in
    (try
       while true do
         Relay.from_agent relay (Eio.Buf_read.line reader)
       done
     with
    | End_of_file | Eio.Io _ | Eio.Buf_read.Buffer_limit_exceeded -> ()
    | Eio.Cancel.Cancelled _ as e -> raise e
    | exn ->
        (* A bug of ours on the agent's output: the channel ends with the
           agent's exit, as any other end, rather than agentd going down
           without an exit frame (C1). *)
        Logs.err (fun m -> m "relaying the agent's output: %s; stopping the agent" (Printexc.to_string exn));
        kill_group ());
    let status = Eio.Process.await adapter in
    adapter_pid := None;
    kill_group ();
    Logs.info (fun m ->
        m "the agent exited (%s); keeping the channel up to %gs"
          (Yojson.Safe.to_string (exit_status_json status))
          linger);
    Relay.agent_exited relay (exit_status_json status);
    Eio.Fiber.first
      (fun () -> Eio.Promise.await (Relay.exit_delivered relay))
      (fun () -> Eio.Time.sleep clock linger);
    status_code status
  in
  let code =
    Eio.Fiber.any
      [
        agent;
        (fun () ->
          Eio.Net.run_server socket
            ~on_error:(fun exn -> Logs.warn (fun m -> m "attach: %s" (Log_text.shown ~max:500 (Printexc.to_string exn))))
            (fun flow _ ->
              incr next_client;
              let id = !next_client in
              Option.iter (Hashtbl.replace clients id) (client_pid flow);
              Fun.protect ~finally:(fun () -> Hashtbl.remove clients id) @@ fun () ->
              serve_attach relay ~token ~activity flow));
        (fun () ->
          Eio.Net.run_server bridges
            ~on_error:(fun exn -> Logs.warn (fun m -> m "MCP bridge: %s" (Log_text.shown ~max:500 (Printexc.to_string exn))))
            (fun flow _ -> serve_bridge ~clock relay flow));
        (fun () ->
          Eio.Condition.loop_no_mutex stop_requested (fun () -> if !stopping then Some () else None);
          Logs.info (fun m -> m "stop requested");
          0);
      ]
  in
  Workspace.close_all ws;
  (* Closing the listening socket (the switch's end) removes its file. *)
  raise (Relay_exit code)

(* agentd attach: the in-container end of [podman exec], copying between
   its stdin/stdout and the socket. *)
let run_attach socket_path =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  match Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Unix socket_path) with
  | exception Eio.Io _ ->
      prerr_endline ("agentd attach: cannot connect to " ^ socket_path);
      exit 1
  | flow ->
      Eio.Fiber.first
        (fun () ->
          (try Eio.Flow.copy (Eio.Stdenv.stdin env) flow with Eio.Io _ -> ());
          (* The host is gone: agentd sees the end of the connection. *)
          (try Eio.Flow.shutdown flow `Send with Eio.Io _ -> ());
          Eio.Fiber.await_cancel ())
        (fun () -> try Eio.Flow.copy flow (Eio.Stdenv.stdout env) with Eio.Io _ -> ())

let run kind host port workspace_root approval_timeout adapter_cmd token_file
    allowed_hosts max_connections agent_user_name =
  Logs.set_reporter (Log_text.reporter ());
  Logs.set_level (Some Logs.Info);
  (* cohttp-eio logs every connection at info level: any client able to
     connect could flood stderr. *)
  List.iter
    (fun src ->
      if String.starts_with ~prefix:"cohttp" (Logs.Src.name src) then
        Logs.Src.set_level src (Some Logs.Warning))
    (Logs.Src.list ());
  match (read_token token_file, agent_user agent_user_name) with
  | Error message, _ | _, Error message -> `Error (false, message)
  | Ok token, Ok run_as ->
      let allowed_hosts = List.map String.lowercase_ascii allowed_hosts in
      Eio_main.run (fun env ->
          try
            run_server env kind host port workspace_root approval_timeout
              adapter_cmd ~token ~allowed_hosts ~max_connections ~run_as
          with Shutdown -> ());
      `Ok ()

let inet_addr =
  let parse s =
    match Unix.inet_addr_of_string s with
    | addr -> Ok addr
    | exception Failure _ -> Error (`Msg ("not an IP address: " ^ s))
  in
  Arg.conv (parse, fun ppf a -> Format.pp_print_string ppf (Unix.string_of_inet_addr a))

let host =
  Arg.value
    (Arg.opt inet_addr Unix.inet_addr_loopback
       (Arg.info [ "host" ] ~docv:"ADDR"
          ~doc:
            "Address to listen on. Inside a container, 0.0.0.0, and publish \
             the port on the host's loopback only."))

let token_file =
  Arg.required
    (Arg.opt (Arg.some Arg.file) None
       (Arg.info [ "token-file" ] ~docv:"PATH"
          ~env:(Cmd.Env.info "AGENTD_TOKEN_FILE")
          ~doc:
            "File holding the bearer token every request must present \
             ($(b,Authorization: Bearer) $(i,TOKEN)). Its first line is used; \
             at least 16 characters. Keep it readable by agentd's user only."))

let max_connections =
  let positive =
    let parse s =
      match int_of_string_opt s with
      | Some n when n > 0 -> Ok n
      | _ -> Error (`Msg ("not a positive integer: " ^ s))
    in
    Arg.conv (parse, Format.pp_print_int)
  in
  Arg.value
    (Arg.opt positive 32
       (Arg.info [ "max-connections" ] ~docv:"N"
          ~doc:
            "Maximum number of open connections, event streams included. \
             Further connections wait until one closes."))

let allowed_hosts =
  Arg.value
    (Arg.opt_all Arg.string [ "127.0.0.1"; "localhost"; "::1" ]
       (Arg.info [ "allowed-host" ] ~docv:"NAME"
          ~doc:
            "Host name accepted in the Host header, any port (repeatable). \
             Defaults to 127.0.0.1, localhost and ::1."))

let adapter =
  Arg.value
    (Arg.opt
       (Arg.enum [ ("mock", Mock); ("claude", Claude); ("vibe", Vibe) ])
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
  let positive =
    let parse s =
      match float_of_string_opt s with
      | Some x when x > 0.0 -> Ok x
      | _ -> Error (`Msg ("not a positive number: " ^ s))
    in
    Arg.conv (parse, Format.pp_print_float)
  in
  Arg.value
    (Arg.opt (Arg.some positive) None
       (Arg.info [ "approval-timeout" ] ~docv:"SECONDS"
          ~doc:
            "Deny an approval nobody has answered after this long. By \
             default, wait for an answer however long it takes: an \
             unattended job then pauses instead of being derailed by \
             denials."))

let adapter_cmd =
  Arg.value
    (Arg.opt (Arg.some Arg.string) None
       (Arg.info [ "adapter-cmd" ] ~docv:"PATH"
          ~doc:"Explicit adapter executable (overrides --adapter)."))

let agent_user_arg =
  Arg.value
    (Arg.opt (Arg.some Arg.string) None
       (Arg.info [ "agent-user" ] ~docv:"USER"
          ~env:(Cmd.Env.info "AGENTD_AGENT_USER")
          ~doc:
            "Run the agent's processes (the adapter, the agent, terminals, MCP \
             bridges) as $(i,USER), with its HOME, so that they cannot read \
             agentd's token or memory, nor reach its socket. agentd then needs \
             CAP_SETUID and CAP_SETGID; the agent's files are served by \
             $(b,agentd fs), run as $(i,USER)."))

let term =
  Term.(
    ret
      (const run $ adapter $ host $ port $ workspace $ approval_timeout
     $ adapter_cmd $ token_file $ allowed_hosts $ max_connections $ agent_user_arg))

(* In /run, where only root writes: not in /tmp, where the agent does (S9). *)
let default_socket = "/run/agentd/attach.sock"

let socket_path =
  Arg.value
    (Arg.opt Arg.string default_socket
       (Arg.info [ "socket" ] ~docv:"PATH" ~doc:"The attach socket (inside the container)."))

(* Not beside the attach socket, whose directory only agentd's user may
   enter: the agent must reach this one. Both directories are agentd's. *)
let default_mcp_socket = "/run/agentd-mcp/mcp.sock"

let mcp_socket =
  Arg.value
    (Arg.opt Arg.string default_mcp_socket
       (Arg.info [ "mcp-socket" ] ~docv:"PATH"
          ~doc:"The socket of the MCP bridges ($(b,agentd mcp-relay)), inside the container."))

let linger =
  let non_negative =
    let parse s =
      match float_of_string_opt s with
      | Some x when x >= 0.0 -> Ok x
      | _ -> Error (`Msg ("not a non-negative number: " ^ s))
    in
    Arg.conv (parse, Format.pp_print_float)
  in
  Arg.value
    (Arg.opt non_negative 60.0
       (Arg.info [ "linger" ] ~docv:"SECONDS"
          ~doc:
            "After the agent exits, how long to keep the channel for a host \
             to attach and learn how it ended, at most: agentd exits as soon \
             as a host has received the exit frame."))

let agent_write_timeout =
  let positive =
    let parse s =
      match float_of_string_opt s with
      | Some x when x > 0.0 -> Ok x
      | _ -> Error (`Msg ("not a positive number: " ^ s))
    in
    Arg.conv (parse, Format.pp_print_float)
  in
  Arg.value
    (Arg.opt positive 30.0
       (Arg.info [ "agent-write-timeout" ] ~docv:"SECONDS"
          ~doc:
            "How long the agent may take nothing from its input while agentd \
             has a message for it. Past that, agentd stops the agent (and \
             all it started) with SIGKILL, and the channel ends with that \
             exit."))

let relay kind workspace_root adapter_cmd token_file socket_path mcp_socket linger write_timeout agent_user_name =
  Logs.set_reporter (Log_text.reporter ());
  Logs.set_level (Some Logs.Info);
  let dirs =
    Result.bind (own_dir (Filename.dirname socket_path) 0o700) (fun () -> own_dir (Filename.dirname mcp_socket) 0o755)
  in
  match (read_token token_file, agent_user agent_user_name, dirs) with
  | Error message, _, _ | _, Error message, _ | _, _, Error message -> `Error (false, message)
  | Ok token, Ok run_as, Ok () ->
      let code =
        try
          Eio_main.run (fun env ->
              run_relay env ~kind ~adapter_cmd ~workspace_root ~token ~socket_path ~mcp_socket ~linger
                ~write_timeout ~run_as)
        with Relay_exit code -> code
      in
      exit code

let relay_cmd =
  Cmd.v
    (Cmd.info "relay"
       ~doc:
         "Relay mode: a host outside the sandbox is the ACP client, attached \
          through the socket (see $(b,agentd attach)). agentd exits with the \
          agent's status.")
    Term.(
      ret
        (const relay $ adapter $ workspace $ adapter_cmd $ token_file $ socket_path $ mcp_socket
       $ linger $ agent_write_timeout $ agent_user_arg))

let attach_cmd =
  Cmd.v
    (Cmd.info "attach"
       ~doc:
         "Connect stdin and stdout to a relay-mode agentd's socket, for \
          $(b,podman exec -i SANDBOX agentd attach).")
    Term.(const run_attach $ socket_path)

let fs_cmd =
  let op =
    Arg.required
      (Arg.pos 0 (Arg.some (Arg.enum [ ("read", `Read); ("write", `Write) ])) None (Arg.info [] ~docv:"read|write"))
  in
  let root = Arg.required (Arg.opt (Arg.some Arg.string) None (Arg.info [ "root" ] ~docv:"DIR")) in
  let path = Arg.required (Arg.opt (Arg.some Arg.string) None (Arg.info [ "path" ] ~docv:"PATH")) in
  let line = Arg.value (Arg.opt (Arg.some Arg.int) None (Arg.info [ "line" ] ~docv:"N")) in
  let limit = Arg.value (Arg.opt (Arg.some Arg.int) None (Arg.info [ "limit" ] ~docv:"N")) in
  Cmd.v
    (Cmd.info "fs"
       ~doc:
         "One of the agent's file operations, run as the agent by agentd \
          --agent-user (internal).")
    Term.(const run_fs $ op $ root $ path $ line $ limit)

let mcp_relay_cmd =
  let server =
    Arg.required
      (Arg.opt (Arg.some Arg.string) None
         (Arg.info [ "server" ] ~docv:"ID" ~doc:"The serverId of the host's MCP server (type acp)."))
  in
  Cmd.v
    (Cmd.info "mcp-relay"
       ~doc:
         "A stdio MCP server for the agent, carrying its messages to the host's \
          MCP server of type acp (MCP over ACP), through a relay-mode agentd. \
          agentd puts it in place of each such server for an agent that does \
          not support them.")
    Term.(const run_mcp_relay $ server $ mcp_socket)

(* The egress proxy (A4): its own container, outside the sandboxes'
   network namespaces; see Egress_proxy. The policy file is control's, read
   again for each request, the last good one kept when it does not parse. *)
let run_egress_proxy port policy_file private_ok ca_dir =
  Logs.set_reporter (Log_text.reporter ());
  Logs.set_level (Some Logs.Info);
  let last = ref { Egress_proxy.sandboxes = []; deny_addresses = [] } in
  (* What the file's reading left out, and its version, as last reported:
     each is said once, when it appears, not at every request. A sandbox
     left out is a fact for control (a problem on its record); a newer
     format, a fact control logs. *)
  let reported = ref ([], Egress_policy.format_version) in
  let policy_fact fields = print_endline ("ABSCIND_PROBLEM " ^ Yojson.Safe.to_string (`Assoc fields)) in
  let report (r : Egress_policy.read) =
    if (r.dropped, r.version) <> !reported then (
      reported := (r.dropped, r.version);
      if r.version > Egress_policy.format_version then (
        Logs.warn (fun m ->
            m "%s: format %d, newer than this proxy's %d: read as far as known" policy_file r.version
              Egress_policy.format_version);
        policy_fact
          [
            ("kind", `String "egress-policy-newer"); ("version", `Int r.version);
            ("known", `Int Egress_policy.format_version);
          ]);
      List.iter
        (fun (d : Egress_policy.dropped) ->
          Logs.err (fun m ->
              m "%s: %s left out (denied everything): %s" policy_file
                (Option.value d.entry ~default:"an entry without a name") d.reason);
          Option.iter
            (fun name ->
              policy_fact
                [ ("kind", `String "egress-policy-invalid"); ("sandbox", `String name); ("reason", `String d.reason) ])
            d.entry)
        r.dropped)
  in
  let load () =
    (* The policy holds credentials: an error never quotes it (Yojson's
       messages do quote their input). Read per sandbox: an entry that
       cannot be read leaves out its sandbox, not the policy. *)
    (match Yojson.Safe.from_file policy_file with
    | json -> (
        match Egress_policy.read_policy json with
        | Ok r ->
            last := r.policy;
            report r
        | Error _ -> Logs.err (fun m -> m "%s: not a valid policy (keeping the previous one)" policy_file))
    | exception Yojson.Json_error _ ->
        Logs.err (fun m -> m "%s: does not parse (keeping the previous policy)" policy_file)
    | exception Sys_error e -> Logs.err (fun m -> m "%s (keeping the previous policy)" e));
    !last
  in
  ignore (load ());
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let socket =
    Eio.Net.listen ~sw ~reuse_addr:true ~backlog:128 env#net (`Tcp (Eio.Net.Ipaddr.V4.any, port))
  in
  Logs.info (fun m -> m "egress proxy on port %d, policy %s" port policy_file);
  print_endline "AGENTD_READY";
  let address_ok = if private_ok then Some (fun _ -> true) else None in
  (* TLS termination (egress stage b): abscind's CA from control, and the
     system's CAs for the real hosts. Without them, a host to terminate is
     refused (502), never tunnelled. *)
  let tls =
    match ca_dir with
    | None -> None
    | Some dir -> (
        (* The system's CAs, read once: an update of them takes a new
           proxy, which control starts whenever the image changes. *)
        match Ca_certs.authenticator () with
        | Error (`Msg e) ->
            Logs.err (fun m -> m "no TLS termination: the system's CAs: %s" e);
            None
        | Ok upstream ->
            Some
              (Egress_proxy.termination ~upstream
                 ~ca:
                   (Egress_proxy.ca_of_files ~cert:(Filename.concat dir "ca.pem")
                      ~key:(Filename.concat dir "ca.key"))))
  in
  (* Facts for control, one JSON line each on stdout (the log is on
     stderr): control follows the proxy's output and turns them into
     problems on the sandboxes' records. *)
  let on_refused sandbox host port reason =
    print_endline
      ("ABSCIND_PROBLEM "
      ^ Yojson.Safe.to_string
          (`Assoc
            ([
               ("kind", `String "egress-refused"); ("sandbox", `String sandbox);
               ("host", `String host); ("port", `Int port);
             ]
            @ match reason with `Not_allowed -> [] | `Terminated_port -> [ ("reason", `String "terminated-port") ])))
  in
  (* What the model API said to the credential control keeps, from the
     API's own calls only (paths under /v1/: an agent's auxiliary
     endpoints may answer otherwise and would make the problem flap). A
     rejection (401) or a quota limit (429) each time (control counts
     repeats); a success once per sandbox after the proxy starts and after
     each of those, so that a problem raised before a restart of the proxy
     clears too. A 403 can be a valid credential not allowed a model or a
     feature, and a 529 an overloaded API: neither is a problem of the
     credential. *)
  let ok = Hashtbl.create 8 in
  let fact fields = print_endline ("ABSCIND_PROBLEM " ^ Yojson.Safe.to_string (`Assoc fields)) in
  let on_answer sandbox ~meth:_ ~path status retry_after =
    if String.starts_with ~prefix:"/v1/" path then
      if status = 401 then (
        Hashtbl.remove ok sandbox;
        fact [ ("kind", `String "model-credential-rejected"); ("sandbox", `String sandbox); ("status", `Int status) ])
      else if status = 429 then (
        Hashtbl.remove ok sandbox;
        fact
          ([ ("kind", `String "model-quota"); ("sandbox", `String sandbox) ]
          @ match retry_after with Some r -> [ ("retryAfter", `String r) ] | None -> []))
      else if status >= 200 && status < 300 && not (Hashtbl.mem ok sandbox) then (
        Hashtbl.replace ok sandbox ();
        fact [ ("kind", `String "model-ok"); ("sandbox", `String sandbox) ])
  in
  Egress_proxy.serve ~net:env#net ~clock:env#clock ~policy:load ?address_ok ~on_refused ~on_answer ?tls socket

let egress_proxy_cmd =
  let port =
    Arg.value (Arg.opt Arg.int 3128 (Arg.info [ "port" ] ~docv:"PORT" ~doc:"The port to listen on, all addresses."))
  in
  let policy =
    Arg.required
      (Arg.opt (Arg.some Arg.file) None
         (Arg.info [ "policy" ] ~docv:"FILE"
            ~doc:"The sandboxes, their credentials and allowed hosts (JSON), written by control."))
  in
  let private_ok =
    Arg.value
      (Arg.flag
         (Arg.info [ "allow-private-addresses" ]
            ~doc:
              "Let allowed names lead to loopback, link-local and private \
               addresses too (refused by default: an allowed name is no \
               reason to reach the host's own network)."))
  in
  let ca =
    Arg.value
      (Arg.opt (Arg.some Arg.dir) None
         (Arg.info [ "ca" ] ~docv:"DIR"
            ~doc:
              "abscind's CA (ca.pem, ca.key, written by control), for the hosts \
               whose TLS the policy says to terminate."))
  in
  Cmd.v
    (Cmd.info "egress-proxy"
       ~doc:
         "The sandboxes' egress proxy: CONNECT to the hosts on each \
          sandbox's list only. Runs in a container of its own, managed by \
          control.")
    Term.(const run_egress_proxy $ port $ policy $ private_ok $ ca)

let () =
  let cmd =
    Cmd.group ~default:term
      (Cmd.info "agentd" ~version:"0.1.0"
         ~doc:
           "ACP sandbox supervisor: an HTTP/SSE interface by default, or a \
            relay for a host outside the sandbox ($(b,agentd relay)).")
      [ relay_cmd; attach_cmd; mcp_relay_cmd; fs_cmd; egress_proxy_cmd ]
  in
  exit (Cmd.eval cmd)
