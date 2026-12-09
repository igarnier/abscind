(** End-to-end test with the Claude adapter and a fake [claude] executable.
    No model call is made. *)

let mkdir_p path =
  let rec loop path =
    if path = "/" || path = "." || path = "" then ()
    else if Sys.file_exists path then ()
    else (
      loop (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  in
  loop path

let executable name =
  Filename.concat (Filename.dirname Sys.executable_name)
    ("../apps/" ^ name ^ "/" ^ name ^ ".exe")

let prepare_workspace () =
  let dir =
    Filename.concat (Sys.getcwd ())
      (Printf.sprintf ".scratch/test-claude-%d" (Unix.getpid ()))
  in
  mkdir_p dir;
  dir

type agentd = { kill : unit -> unit; wait : unit -> unit; port : int }

let token = "test-token-0123456789abcdef"

(* A token file readable by its owner only, as agentd expects. *)
let token_file () =
  let path = Filename.temp_file "agentd-token" "" in
  Out_channel.with_open_bin path (fun oc -> output_string oc (token ^ "\n"));
  Unix.chmod path 0o600;
  path

let start_agentd ~sw ~mgr ~env ~workspace =
  let parent_in, child_out = Eio.Process.pipe ~sw mgr in
  let proc =
    Eio.Process.spawn ~sw mgr ~stdin:(Eio.Flow.string_source "")
      ~stdout:child_out ~stderr:(Eio.Stdenv.stderr env)
      [
        executable "agentd";
        "--adapter-cmd";
        executable "claude_adapter";
        "--workspace";
        workspace;
        "--port";
        "0";
        "--token-file";
        token_file ();
      ]
  in
  let reader = Eio.Buf_read.of_flow ~max_size:(1024 * 1024) parent_in in
  let rec wait_ready () =
    match Eio.Buf_read.line reader with
    | line -> (
        match Scanf.sscanf line "AGENTD_READY {\"port\":%d}" (fun port -> port) with
        | port -> port
        | exception (Eio.Cancel.Cancelled _ as e) -> raise e
        | exception _ -> wait_ready ())
    | exception End_of_file -> Alcotest.fail "agentd exited before becoming ready"
  in
  let port = wait_ready () in
  {
    kill = (fun () -> Eio.Process.signal proc Sys.sigkill);
    wait = (fun () -> ignore (Eio.Process.await proc));
    port;
  }

let uri port path =
  Uri.of_string (Printf.sprintf "http://127.0.0.1:%d%s" port path)

let call ~sw ~client ~port ~meth ~path ?body () =
  let headers =
    Http.Header.of_list
      [
        ("content-type", "application/json");
        ("authorization", "Bearer " ^ token);
      ]
  in
  let body = Option.map Cohttp_eio.Body.of_string body in
  let response, response_body =
    Cohttp_eio.Client.call client ~sw ~headers ?body meth (uri port path)
  in
  let status = Cohttp.Code.code_of_status (Http.Response.status response) in
  let text =
    Eio.Buf_read.(of_flow ~max_size:(1024 * 1024) response_body |> take_all)
  in
  (status, text)

let json text = Yojson.Safe.from_string text
let member key json = Yojson.Safe.Util.member key json

let string_member key json =
  match member key json with `String s -> s | _ -> Alcotest.fail ("missing " ^ key)

let open_sse ~sw ~net ~port path =
  let flow = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  let request =
    Printf.sprintf
      "GET %s HTTP/1.1\r\nHost: 127.0.0.1\r\nAuthorization: Bearer %s\r\nAccept: text/event-stream\r\nConnection: keep-alive\r\n\r\n"
      path token
  in
  Eio.Flow.copy_string request flow;
  let reader = Eio.Buf_read.of_flow ~max_size:(1024 * 1024) flow in
  let rec skip_headers () =
    match Eio.Buf_read.line reader with "" -> () | _ -> skip_headers ()
  in
  skip_headers ();
  (flow, reader)

let next_event reader =
  let rec loop () =
    match Eio.Buf_read.line reader with
    | line ->
        let prefix = "data: " in
        if
          String.length line >= String.length prefix
          && String.sub line 0 (String.length prefix) = prefix
        then
          Some
            (json
               (String.sub line (String.length prefix)
                  (String.length line - String.length prefix)))
        else loop ()
    | exception End_of_file -> None
  in
  loop ()

let collect_until reader kind =
  let rec loop acc =
    match next_event reader with
    | Some event ->
        let events = event :: acc in
        if string_member "type" event = kind then List.rev events else loop events
    | None -> Alcotest.fail ("SSE stream ended before " ^ kind)
  in
  loop []

let find_update events acp_type =
  List.find_opt
    (fun event ->
      match member "acpType" event with
      | `String t -> String.equal t acp_type
      | _ -> false)
    events

let test_adapter () =
  Unix.putenv "CLAUDE_BIN" (executable "fake_claude");
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let workspace = prepare_workspace () in
  let agentd = start_agentd ~sw ~mgr ~env ~workspace in
  let client = Cohttp_eio.Client.make ~https:None net in
  let status, body =
    call ~sw ~client ~port:agentd.port ~meth:`POST ~path:"/v1/sessions"
      ~body:{|{"title":"fake-claude"}|} ()
  in
  Alcotest.(check int) "session status" 201 status;
  let session_id = string_member "id" (json body) in
  let sse_flow, events =
    open_sse ~sw ~net ~port:agentd.port
      ("/v1/sessions/" ^ session_id ^ "/events")
  in
  let status, _ =
    call ~sw ~client ~port:agentd.port ~meth:`POST
      ~path:("/v1/sessions/" ^ session_id ^ "/turns")
      ~body:{|{"prompt":"hello"}|} ()
  in
  Alcotest.(check int) "turn status" 202 status;
  let collected = collect_until events "turn_completed" in
  let message =
    match find_update collected "agent_message_chunk" with
    | Some event -> (
        let update = member "update" event in
        match member "text" (member "content" update) with
        | `String text -> text
        | _ -> Alcotest.fail "message chunk has no text")
    | None -> Alcotest.fail "no agent_message_chunk"
  in
  Alcotest.(check string) "fake text" "fake reply" message;
  let tool_call =
    match find_update collected "tool_call" with
    | Some event -> member "update" event
    | None -> Alcotest.fail "no tool_call"
  in
  Alcotest.(check string) "tool id" "tool-1"
    (string_member "toolCallId" tool_call);
  let tool_update =
    match find_update collected "tool_call_update" with
    | Some event -> member "update" event
    | None -> Alcotest.fail "no tool_call_update"
  in
  Alcotest.(check string) "tool status" "completed"
    (string_member "status" tool_update);
  let completed = List.hd (List.rev collected) in
  Alcotest.(check string) "stop reason" "end_turn"
    (string_member "stopReason" completed);
  let status, _ =
    call ~sw ~client ~port:agentd.port ~meth:`DELETE
      ~path:("/v1/sessions/" ^ session_id) ()
  in
  Alcotest.(check int) "delete status" 204 status;
  Eio.Flow.close sse_flow;
  agentd.kill ();
  agentd.wait ()

(* Claude's permission prompt shows up as an agentd approval; approving it
   over HTTP lets the tool run. *)
let test_permission_via_agentd () =
  Unix.putenv "CLAUDE_BIN" (executable "fake_claude");
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let agentd = start_agentd ~sw ~mgr ~env ~workspace:(prepare_workspace ()) in
  let client = Cohttp_eio.Client.make ~https:None net in
  let post path body =
    call ~sw ~client ~port:agentd.port ~meth:`POST ~path ~body ()
  in
  let status, body = post "/v1/sessions" "{}" in
  Alcotest.(check int) "session status" 201 status;
  let session_id = string_member "id" (json body) in
  let sse_flow, events =
    open_sse ~sw ~net ~port:agentd.port ("/v1/sessions/" ^ session_id ^ "/events")
  in
  let status, _ =
    post ("/v1/sessions/" ^ session_id ^ "/turns") {|{"prompt":"permission"}|}
  in
  Alcotest.(check int) "turn status" 202 status;
  let approval =
    match List.rev (collect_until events "approval_required") with
    | event :: _ -> event
    | [] -> Alcotest.fail "no approval"
  in
  Alcotest.(check string) "tool call" "tool-1"
    (string_member "toolCallId" (member "toolCall" approval));
  let status, _ =
    post
      ("/v1/approvals/" ^ string_member "approvalId" approval)
      {|{"decision":"allow"}|}
  in
  Alcotest.(check int) "approval status" 200 status;
  let collected = collect_until events "turn_completed" in
  (match find_update collected "tool_call_update" with
  | Some event ->
      Alcotest.(check string) "tool ran" "completed"
        (string_member "status" (member "update" event))
  | None -> Alcotest.fail "no tool_call_update");
  Alcotest.(check string) "stop reason" "end_turn"
    (string_member "stopReason" (List.hd (List.rev collected)));
  Eio.Flow.close sse_flow;
  agentd.kill ();
  agentd.wait ()

(* The adapter alone, driven over ACP by an in-process client. *)

let with_adapter ?(claude_bin = executable "fake_claude") ?(extra = []) f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let child_in, parent_out = Eio.Process.pipe ~sw mgr in
  let parent_in, child_out = Eio.Process.pipe ~sw mgr in
  let proc =
    Eio.Process.spawn ~sw mgr ~stdin:child_in ~stdout:child_out
      ~stderr:(Eio.Stdenv.stderr env)
      ([
         executable "claude_adapter";
         "--claude-bin";
         claude_bin;
         "--interrupt-grace";
         "0.3";
       ]
      @ extra)
  in
  Eio.Flow.close child_in;
  Eio.Flow.close child_out;
  let client =
    Acp_client.create ~sw ~clock
      ~input:(Eio.Buf_read.of_flow ~max_size:(1024 * 1024) parent_in)
      ~write:(fun text -> Eio.Flow.copy_string text parent_out)
      ~handlers:(Acp_client.default_handlers ~on_update:ignore)
  in
  Fun.protect
    ~finally:(fun () ->
      try Eio.Process.signal proc Sys.sigkill with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ())
    (fun () ->
      (match
         Acp_client.initialize client
           ~client_info:(Acp.client_info ~name:"test" ~version:"0")
           ()
       with
      | Ok _ -> ()
      | Error failure -> Alcotest.fail (Jsonrpc.Peer.string_of_failure failure));
      f ~sw ~clock ~proc ~close_stdin:(fun () -> Eio.Flow.close parent_out)
        client)

let ok = function
  | Ok x -> x
  | Error failure -> Alcotest.fail (Jsonrpc.Peer.string_of_failure failure)

let stop_reason =
  Alcotest.testable
    (fun ppf r -> Format.pp_print_string ppf (Acp.string_of_stop_reason r))
    ( = )

let prompt client session_id text =
  Acp_client.prompt client ~session_id ~prompt:[ Acp.Text text ]

(* Claude dying mid-turn fails the turn with an error, rather than passing
   it off as a refusal; the next prompt starts a new Claude. *)
let test_crash () =
  with_adapter @@ fun ~sw:_ ~clock:_ ~proc:_ ~close_stdin:_ client ->
  let session_id = ok (Acp_client.new_session client ~cwd:(Sys.getcwd ()) ()) in
  (match prompt client session_id "crash" with
  | Error (Jsonrpc.Peer.Remote { code = Internal_error; _ }) -> ()
  | Error failure ->
      Alcotest.fail ("unexpected failure: " ^ Jsonrpc.Peer.string_of_failure failure)
  | Ok reason ->
      Alcotest.fail ("crash reported as " ^ Acp.string_of_stop_reason reason));
  Alcotest.check stop_reason "next turn" Acp.End_turn
    (ok (prompt client session_id "hello"))

(* zn6y2cme: a spawn of Claude that fails (no such binary) fails the turn
   and leaves no file descriptor behind: each failure used to keep its four
   pipe ends until the adapter exited. *)
let test_failed_spawn () =
  with_adapter ~claude_bin:"/nonexistent/claude" @@ fun ~sw:_ ~clock:_ ~proc ~close_stdin:_ client ->
  let fds () = Array.length (Sys.readdir (Printf.sprintf "/proc/%d/fd" (Eio.Process.pid proc))) in
  let session_id = ok (Acp_client.new_session client ~cwd:(Sys.getcwd ()) ()) in
  let fail () =
    match prompt client session_id "hello" with
    | Error (Jsonrpc.Peer.Remote { code = Internal_error; _ }) -> ()
    | Error failure -> Alcotest.fail ("unexpected failure: " ^ Jsonrpc.Peer.string_of_failure failure)
    | Ok reason -> Alcotest.fail ("a failed spawn reported as " ^ Acp.string_of_stop_reason reason)
  in
  (* Once first, so that whatever the adapter opens once is open. *)
  fail ();
  let before = fds () in
  for _ = 1 to 5 do fail () done;
  Alcotest.(check int) "open fds, after five more failed spawns" before (fds ())

let fails_internally what = function
  | Error (Jsonrpc.Peer.Remote { code = Internal_error; _ }) -> ()
  | Error failure -> Alcotest.failf "%s: unexpected failure: %s" what (Jsonrpc.Peer.string_of_failure failure)
  | Ok reason -> Alcotest.failf "%s: reported as %s" what (Acp.string_of_stop_reason reason)

let exits_with what expected proc =
  match Eio.Process.await proc with
  | `Exited n -> Alcotest.(check int) what expected n
  | `Signaled n -> Alcotest.failf "%s: killed by signal %d" what n

(* With --no-restart (relay mode), the crash still fails the turn, then the
   adapter exits with Claude's status: no silent restart. Another session's
   turn is answered too, as cancelled (metthp3v). *)
let test_crash_no_restart () =
  with_adapter ~extra:[ "--no-restart" ] @@ fun ~sw ~clock ~proc ~close_stdin:_ client ->
  let session () = ok (Acp_client.new_session client ~cwd:(Sys.getcwd ()) ()) in
  let crashes = session () and hangs = session () in
  let hanging = Eio.Fiber.fork_promise ~sw (fun () -> prompt client hangs "hang") in
  Eio.Time.sleep clock 0.2;
  fails_internally "the crashed turn" (prompt client crashes "crash");
  Alcotest.check stop_reason "the other turn" Acp.Cancelled (ok (Eio.Promise.await_exn hanging));
  exits_with "Claude's status" 1 proc

(* While the adapter ends, no Claude is started: not for a prompt sent on the
   crashed turn's error, nor for one that was waiting for an old model's process
   to end (1 s here), which keeps the adapter from exiting meanwhile. *)
let test_no_start_while_ending () =
  let starts = Filename.temp_file "fake-claude" ".starts" in
  Unix.putenv "FAKE_CLAUDE_STARTS" starts;
  Unix.putenv "FAKE_CLAUDE_EXIT_DELAY" "1";
  Fun.protect ~finally:(fun () ->
      Unix.putenv "FAKE_CLAUDE_STARTS" "";
      Unix.putenv "FAKE_CLAUDE_EXIT_DELAY" "";
      Sys.remove starts)
  @@ fun () ->
  with_adapter ~extra:[ "--no-restart" ] @@ fun ~sw ~clock ~proc ~close_stdin:_ client ->
  let session () = ok (Acp_client.new_session client ~cwd:(Sys.getcwd ()) ()) in
  let crashes = session () and waits = session () in
  Alcotest.check stop_reason "a turn" Acp.End_turn (ok (prompt client waits "hello"));
  (match
     Jsonrpc.Peer.request (Acp_client.rpc client) "session/set_config_option"
       (`Assoc [ ("sessionId", `String waits); ("configId", `String "model"); ("value", `String "opus") ])
   with
  | Ok _ -> ()
  | Error _ -> Alcotest.fail "set_config_option failed");
  let waiting = Eio.Fiber.fork_promise ~sw (fun () -> prompt client waits "hello") in
  fails_internally "the crashed turn" (prompt client crashes "killed");
  fails_internally "a prompt on its error" (prompt client crashes "hello");
  Alcotest.(check bool) "the other one still waits" false (Eio.Promise.is_resolved waiting);
  fails_internally "the one that waited" (Eio.Promise.await_exn waiting);
  exits_with "as a shell has SIGKILL" 137 proc;
  Eio.Time.sleep clock 0.3;
  Alcotest.(check int) "each session's first Claude, and no other" 2
    (List.length (In_channel.with_open_text starts In_channel.input_lines))

let test_mute_no_restart () =
  with_adapter ~extra:[ "--no-restart" ] @@ fun ~sw:_ ~clock ~proc ~close_stdin:_ client ->
  let session_id = ok (Acp_client.new_session client ~cwd:(Sys.getcwd ()) ()) in
  fails_internally "its turn" (prompt client session_id "mute");
  fails_internally "no other is started" (prompt client session_id "hello");
  match Eio.Time.with_timeout clock 15. (fun () -> Ok (exits_with "killed after 5 s" 137 proc)) with
  | Ok () -> ()
  | Error `Timeout -> Alcotest.fail "the adapter did not exit"

(* The session's MCP servers reach Claude as an --mcp-config file (0600),
   in Claude's format, with --strict-mcp-config; secrets in the file only. *)
let test_mcp_config () =
  let record = Filename.temp_file "fake-claude" ".record" in
  Unix.putenv "FAKE_CLAUDE_RECORD" record;
  Fun.protect ~finally:(fun () -> Unix.putenv "FAKE_CLAUDE_RECORD" ""; Sys.remove record) @@ fun () ->
  with_adapter @@ fun ~sw:_ ~clock:_ ~proc:_ ~close_stdin:_ client ->
  let servers =
    [
      `Assoc
        [
          ("name", `String "tools");
          ("command", `String "/opt/agent/bin/agentd");
          ("args", `List [ `String "mcp-relay"; `String "--server"; `String "x:1" ]);
          ("env", `List [ `Assoc [ ("name", `String "API_KEY"); ("value", `String "s3cret-env") ] ]);
        ];
      `Assoc
        [
          ("type", `String "http");
          ("name", `String "web");
          ("url", `String "http://127.0.0.1:9/mcp");
          ("headers", `List [ `Assoc [ ("name", `String "Authorization"); ("value", `String "Bearer s3cret-header") ] ]);
        ];
      `Assoc [ ("type", `String "acp"); ("name", `String "board"); ("serverId", `String "b:1") ];
    ]
  in
  let session_id = ok (Acp_client.new_session client ~cwd:(Sys.getcwd ()) ~mcp_servers:servers ()) in
  ignore (ok (prompt client session_id "hello"));
  let contains h n =
    let lh = String.length h and ln = String.length n in
    let rec at i = i + ln <= lh && (String.sub h i ln = n || at (i + 1)) in
    at 0
  in
  let lines = In_channel.with_open_bin record In_channel.input_all |> String.split_on_char '\n' in
  match lines with
  | args :: perm :: config :: _ ->
      Alcotest.(check bool) "--strict-mcp-config" true (contains args "--strict-mcp-config");
      Alcotest.(check string) "mode 0600" "600" perm;
      let expected =
        {|{"mcpServers":{"tools":{"type":"stdio","command":"/opt/agent/bin/agentd","args":["mcp-relay","--server","x:1"],"env":{"API_KEY":"s3cret-env"}},"web":{"type":"http","url":"http://127.0.0.1:9/mcp","headers":{"Authorization":"Bearer s3cret-header"}}}}|}
      in
      Alcotest.(check string) "Claude's format; acp left out" expected config;
      Alcotest.(check bool) "no secret on the command line" false (contains args "s3cret")
  | _ -> Alcotest.fail "nothing recorded"

(* The model as a session config option: offered at session/new from
   ABSCIND_MODELS; changed with session/set_config_option, from the next
   turn, by a new Claude process resuming the session. *)
let test_model_option ?(extra = []) () =
  let record = Filename.temp_file "fake-claude" ".record" in
  Unix.putenv "FAKE_CLAUDE_RECORD" record;
  Unix.putenv "ABSCIND_MODELS" {|[{"id": "default", "name": "Default"}, {"id": "opus", "name": "Opus"}]|};
  Fun.protect
    ~finally:(fun () ->
      Unix.putenv "FAKE_CLAUDE_RECORD" "";
      Unix.putenv "ABSCIND_MODELS" "";
      Sys.remove record)
  @@ fun () ->
  with_adapter ~extra @@ fun ~sw:_ ~clock:_ ~proc:_ ~close_stdin:_ client ->
  let rpc = Acp_client.rpc client in
  let request m p = match Jsonrpc.Peer.request rpc m p with Ok r -> r | Error _ -> Alcotest.failf "%s failed" m in
  let member k = function `Assoc l -> List.assoc_opt k l | _ -> None in
  let option_of r =
    match member "configOptions" r with Some (`List [ o ]) -> o | _ -> Alcotest.fail "no model option"
  in
  let current o = match member "currentValue" o with Some (`String v) -> v | _ -> "" in
  let created = request "session/new" (`Assoc [ ("cwd", `String (Sys.getcwd ())); ("mcpServers", `List []) ]) in
  let session_id = match member "sessionId" created with Some (`String s) -> s | _ -> Alcotest.fail "no id" in
  let o = option_of created in
  Alcotest.(check (option string)) "category" (Some "model")
    (match member "category" o with Some (`String c) -> Some c | _ -> None);
  Alcotest.(check string) "current: the default" "default" (current o);
  Alcotest.(check (list string)) "values from ABSCIND_MODELS" [ "default"; "opus" ]
    (match member "options" o with
    | Some (`List l) -> List.filter_map (fun v -> match member "value" v with Some (`String s) -> Some s | _ -> None) l
    | _ -> []);
  let args () = List.hd (String.split_on_char '\n' (In_channel.with_open_bin record In_channel.input_all)) in
  let words () = String.split_on_char ' ' (args ()) in
  ignore (ok (prompt client session_id "hello"));
  Alcotest.(check bool) "first turn: no --model" false (List.mem "--model" (words ()));
  let changed =
    request "session/set_config_option"
      (`Assoc [ ("sessionId", `String session_id); ("configId", `String "model"); ("value", `String "opus") ])
  in
  Alcotest.(check string) "the answer has the new value" "opus" (current (option_of changed));
  ignore (ok (prompt client session_id "again"));
  let rec after k = function x :: y :: _ when x = k -> Some y | _ :: rest -> after k rest | [] -> None in
  Alcotest.(check bool) "next turn: --model=opus" true (List.mem "--model=opus" (words ()));
  Alcotest.(check (option string)) "the same conversation" (Some session_id) (after "--resume" (words ()));
  (* Back to the default: no --model at all. *)
  ignore
    (request "session/set_config_option"
       (`Assoc [ ("sessionId", `String session_id); ("configId", `String "model"); ("value", `String "default") ]));
  ignore (ok (prompt client session_id "and again"));
  Alcotest.(check bool) "default: no --model" false
    (List.exists (fun w -> String.starts_with ~prefix:"--model" w) (words ()));
  (match Jsonrpc.Peer.request rpc "session/set_config_option"
           (`Assoc [ ("sessionId", `String session_id); ("configId", `String "model"); ("value", `String "--dangerously-skip-permissions") ]) with
  | Ok _ -> Alcotest.fail "a value starting with - accepted"
  | Error _ -> ());
  (match Jsonrpc.Peer.request rpc "session/set_config_option"
           (`Assoc [ ("sessionId", `String session_id); ("configId", `String "effort"); ("value", `String "x") ]) with
  | Ok _ -> Alcotest.fail "an unknown option accepted"
  | Error _ -> ())

(* session/load and session/resume: the ACP id is Claude's session id;
   load replays the transcript, resume does not, and either way the next
   prompt resumes Claude ([--resume ID]). *)
(* Every "CWD" in [l], marked with \001 (which JSON text never holds). *)
let replace_cwd l =
  let b = Buffer.create (String.length l) in
  let n = String.length l in
  let rec go i =
    if i < n then
      if i + 3 <= n && String.sub l i 3 = "CWD" then (
        Buffer.add_char b '\001';
        go (i + 3))
      else (
        Buffer.add_char b l.[i];
        go (i + 1))
  in
  go 0;
  Buffer.contents b

let test_reopen () =
  let config = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "claude-config-%d" (Unix.getpid ())) in
  let id = "0f1e2d3c-4b5a-4968-8776-655443322110" in
  let project = Filename.concat (Filename.concat config "projects") "-workspace" in
  ignore (Sys.command ("mkdir -p " ^ Filename.quote project));
  let line j = Yojson.Safe.to_string (Yojson.Safe.from_string j) in
  Out_channel.with_open_bin (Filename.concat project (id ^ ".jsonl")) (fun oc ->
      List.iter
        (fun l ->
          (* CWD stands for the test's directory. *)
          let l = String.concat (Sys.getcwd ()) (String.split_on_char '\001' (replace_cwd l)) in
          output_string oc (line l ^ "\n"))
        [
          {|{"type":"summary","summary":"x"}|};
          {|{"type":"user","cwd":"CWD","message":{"role":"user","content":"Paint the shed"}}|};
          {|{"type":"assistant","message":{"role":"assistant","content":[{"type":"thinking","thinking":"hmm"},{"type":"text","text":"Which colour?"},{"type":"tool_use","id":"t1","name":"Bash","input":{"command":"echo painted"}}]}}|};
          {|{"type":"user","isSidechain":true,"message":{"role":"user","content":"a subagent's prompt"}}|};
          {|{"type":"user","message":{"role":"user","content":[{"type":"tool_result","tool_use_id":"t1","content":"painted","is_error":false}]}}|};
          {|{"type":"assistant","message":{"role":"assistant","content":[{"type":"text","text":"Done."}]}}|};
        ]);
  let record = Filename.temp_file "fake-claude" ".record" in
  Unix.putenv "CLAUDE_CONFIG_DIR" config;
  Unix.putenv "FAKE_CLAUDE_RECORD" record;
  Fun.protect
    ~finally:(fun () ->
      Unix.putenv "CLAUDE_CONFIG_DIR" "";
      Unix.putenv "FAKE_CLAUDE_RECORD" "";
      ignore (Sys.command ("rm -rf " ^ Filename.quote config ^ " " ^ Filename.quote record)))
  @@ fun () ->
  with_adapter @@ fun ~sw:_ ~clock:_ ~proc:_ ~close_stdin:_ client ->
  let updates = ref [] in
  Acp_client.set_handlers client
    (Acp_client.default_handlers ~on_update:(fun (u : Acp.session_update) -> updates := u :: !updates));
  let caps = Option.get (Acp_client.agent_capabilities client) in
  Alcotest.(check string) "loadSession advertised" "true" (Yojson.Safe.to_string (Option.get (Acp.member "loadSession" caps)));
  Alcotest.(check bool) "resume advertised" true
    (Option.bind (Acp.member "sessionCapabilities" caps) (Acp.member "resume") <> None);
  let args () =
    match In_channel.with_open_bin record In_channel.input_all |> String.split_on_char '\n' with
    | a :: _ -> a
    | [] -> ""
  in
  let contains h n =
    let lh = String.length h and ln = String.length n in
    let rec at i = i + ln <= lh && (String.sub h i ln = n || at (i + 1)) in
    at 0
  in
  (* load: the replay, in order, then the conversation goes on. *)
  ok (Acp_client.load_session client ~session_id:id ~cwd:(Sys.getcwd ()) ());
  let seen =
    List.rev_map
      (fun (u : Acp.session_update) ->
        u.kind ^ ":"
        ^ match Acp.member "content" u.update with
          | Some c -> Option.value (Acp.string_member "text" c) ~default:""
          | None -> Option.value (Acp.string_member "status" u.update) ~default:"")
      !updates
  in
  Alcotest.(check (list string)) "the replay"
    [
      "user_message_chunk:Paint the shed"; "agent_thought_chunk:hmm"; "agent_message_chunk:Which colour?";
      "tool_call:in_progress"; "tool_call_update:"; "agent_message_chunk:Done.";
    ]
    seen;
  ignore (ok (prompt client id "go on"));
  Alcotest.(check bool) "load: Claude resumed" true (contains (args ()) ("--resume " ^ id));
  (* resume, after closing it: no replay, Claude resumed too. *)
  ignore (Acp_client.close_session client ~session_id:id);
  updates := [];
  ok (Acp_client.resume_session client ~session_id:id ~cwd:(Sys.getcwd ()) ());
  Alcotest.(check int) "resume: no replay" 0 (List.length !updates);
  ignore (ok (prompt client id "and more"));
  Alcotest.(check bool) "resume: Claude resumed" true (contains (args ()) ("--resume " ^ id));
  (* Another cwd than the session's: refused at once. *)
  (match Acp_client.resume_session client ~session_id:id ~cwd:"/elsewhere" () with
  | Error (Jsonrpc.Peer.Remote { code = Invalid_params; _ }) -> ()
  | _ -> Alcotest.fail "a reopen in another cwd was accepted");
  (* Unknown and malformed ids. *)
  (match Acp_client.load_session client ~session_id:"0f1e2d3c-4b5a-4968-8776-000000000000" ~cwd:"/workspace" () with
  | Error (Jsonrpc.Peer.Remote _) -> ()
  | _ -> Alcotest.fail "an unknown session was loaded");
  List.iter
    (fun bad ->
      match Acp_client.resume_session client ~session_id:bad ~cwd:"/workspace" () with
      | Error (Jsonrpc.Peer.Remote _) -> ()
      | _ -> Alcotest.failf "a malformed id was resumed: %s" bad)
    [ "../../etc/passwd"; String.make 36 '-'; "0f1e2d3c4b5a-4968-8776-655443322110-" ];
  (* A new session's id is Claude's session id. *)
  let fresh = ok (Acp_client.new_session client ~cwd:(Sys.getcwd ()) ()) in
  ignore (ok (prompt client fresh "hello"));
  Alcotest.(check bool) "new: --session-id is the ACP id" true (contains (args ()) ("--session-id " ^ fresh))

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec loop i =
    i + ln <= lh && (String.sub haystack i ln = needle || loop (i + 1))
  in
  loop 0

(* Claude's permission prompts reach the client as
   session/request_permission, and the client's answer gets back to Claude
   (the fake reports it as the tool's result). *)
let test_permission () =
  with_adapter @@ fun ~sw:_ ~clock:_ ~proc:_ ~close_stdin:_ client ->
  let session_id = ok (Acp_client.new_session client ~cwd:(Sys.getcwd ()) ()) in
  let run ?(text = "permission") answer =
    let asked = ref [] and updates = ref [] in
    Acp_client.set_handlers client
      {
        (Acp_client.default_handlers ~on_update:(fun update ->
             updates := update :: !updates))
        with
        on_permission =
          (fun request ->
            asked := request :: !asked;
            answer);
      };
    let reason = ok (prompt client session_id text) in
    Alcotest.check stop_reason "turn ends" Acp.End_turn reason;
    let request =
      match !asked with
      | [ request ] -> request
      | _ -> Alcotest.fail "expected exactly one permission request"
    in
    let result =
      match
        List.find_opt
          (fun (u : Acp.session_update) -> u.kind = "tool_call_update")
          !updates
      with
      | Some u -> u.update
      | None -> Alcotest.fail "no tool_call_update"
    in
    (request, result)
  in
  let request, result = run (Some "allow") in
  Alcotest.(check (option string)) "tool call" (Some "tool-1")
    (Acp.string_member "toolCallId" request.tool_call);
  let option_ids (request : Acp.permission_request) =
    List.map (fun (o : Acp.permission_option) -> o.option_id) request.options
  in
  Alcotest.(check (list string)) "options" [ "allow"; "always"; "reject" ]
    (option_ids request);
  Alcotest.(check (option string)) "allowed: ran" (Some "completed")
    (Acp.string_member "status" result);
  Alcotest.(check bool) "allowed: with its input" true
    (contains (Yojson.Safe.to_string result) "ran: echo hi");
  Alcotest.(check bool) "allowed once: nothing remembered" false
    (contains (Yojson.Safe.to_string result) "remembered");
  (* "Always allow" sends Claude's suggested rule back, for this session
     only rather than in the workspace's settings. *)
  let _, result = run (Some "always") in
  let text = Yojson.Safe.to_string result in
  Alcotest.(check (option string)) "always: ran" (Some "completed")
    (Acp.string_member "status" result);
  Alcotest.(check bool) "always: rule sent back" true
    (contains text {|\"ruleContent\":\"echo hi\"|});
  Alcotest.(check bool) "always: for this session" true
    (contains text {|\"destination\":\"session\"|}
    && not (contains text "localSettings"));
  (* Claude may forbid offering it. *)
  let request, _ = run ~text:"permission suppress" (Some "allow") in
  Alcotest.(check (list string)) "suppressed: options" [ "allow"; "reject" ]
    (option_ids request);
  let _, result = run (Some "reject") in
  Alcotest.(check (option string)) "rejected: failed" (Some "failed")
    (Acp.string_member "status" result);
  Alcotest.(check bool) "rejected: says so" true
    (contains (Yojson.Safe.to_string result) "rejected");
  let _, result = run None in
  Alcotest.(check (option string)) "cancelled: failed" (Some "failed")
    (Acp.string_member "status" result);
  Alcotest.(check bool) "cancelled: says so" true
    (contains (Yojson.Safe.to_string result) "cancelled")

(* Cancelling interrupts the turn: it ends without waiting for the kill
   fallback, and the same Claude process serves the next turn. *)
let test_cancel_interrupts () =
  let pid_file = Filename.temp_file "fake-claude" ".pid" in
  Unix.putenv "FAKE_CLAUDE_PID_FILE" pid_file;
  let read_pid () = int_of_string (In_channel.with_open_text pid_file input_line) in
  with_adapter @@ fun ~sw ~clock ~proc:_ ~close_stdin:_ client ->
  let session_id = ok (Acp_client.new_session client ~cwd:(Sys.getcwd ()) ()) in
  let first = Eio.Fiber.fork_promise ~sw (fun () -> prompt client session_id "hang") in
  Eio.Time.sleep clock 0.2;
  let claude = read_pid () in
  ok (Acp_client.cancel client ~session_id);
  (match
     Eio.Time.with_timeout clock 0.2 (fun () -> Ok (Eio.Promise.await_exn first))
   with
  | Ok result -> Alcotest.check stop_reason "cancelled" Acp.Cancelled (ok result)
  | Error `Timeout -> Alcotest.fail "interrupted turn did not end");
  Alcotest.check stop_reason "next turn" Acp.End_turn
    (ok (prompt client session_id "hello"));
  Alcotest.(check int) "same Claude" claude (read_pid ());
  Sys.remove pid_file

(* A Claude that ignores the interrupt is killed after the grace period.
   Its output can then end after the next turn has started a new Claude
   (here, a background process holds it open for 1s). That late end must
   not affect the new turn. *)
let test_cancel_then_prompt () =
  with_adapter @@ fun ~sw ~clock ~proc:_ ~close_stdin:_ client ->
  let session_id = ok (Acp_client.new_session client ~cwd:(Sys.getcwd ()) ()) in
  let first =
    Eio.Fiber.fork_promise ~sw (fun () -> prompt client session_id "stubborn")
  in
  Eio.Time.sleep clock 0.2;
  ok (Acp_client.cancel client ~session_id);
  Alcotest.check stop_reason "cancelled" Acp.Cancelled
    (ok (Eio.Promise.await_exn first));
  Alcotest.check stop_reason "next turn" Acp.End_turn
    (ok (prompt client session_id "slow"))

(* A cancel while the adapter replaces Claude for another model (the old one
   takes 1 s to exit here): the prompt is never written, the turn ends
   cancelled, and nothing of it reaches the next turn, which must not end
   until it is cancelled in turn (C10). *)
let test_cancel_while_starting () =
  Unix.putenv "FAKE_CLAUDE_EXIT_DELAY" "1";
  Unix.putenv "ABSCIND_MODELS" {|[{"id": "default", "name": "Default"}, {"id": "opus", "name": "Opus"}]|};
  Fun.protect ~finally:(fun () ->
      Unix.putenv "FAKE_CLAUDE_EXIT_DELAY" "";
      Unix.putenv "ABSCIND_MODELS" "")
  @@ fun () ->
  with_adapter @@ fun ~sw ~clock ~proc:_ ~close_stdin:_ client ->
  let session_id = ok (Acp_client.new_session client ~cwd:(Sys.getcwd ()) ()) in
  Alcotest.check stop_reason "first turn" Acp.End_turn (ok (prompt client session_id "hello"));
  (match
     Jsonrpc.Peer.request (Acp_client.rpc client) "session/set_config_option"
       (`Assoc [ ("sessionId", `String session_id); ("configId", `String "model"); ("value", `String "opus") ])
   with
  | Ok _ -> ()
  | Error _ -> Alcotest.fail "set_config_option failed");
  let second = Eio.Fiber.fork_promise ~sw (fun () -> prompt client session_id "slow") in
  Eio.Time.sleep clock 0.3;
  ok (Acp_client.cancel client ~session_id);
  (match Eio.Time.with_timeout clock 3.0 (fun () -> Ok (Eio.Promise.await_exn second)) with
  | Ok result -> Alcotest.check stop_reason "cancelled while starting" Acp.Cancelled (ok result)
  | Error `Timeout -> Alcotest.fail "the cancelled turn did not end");
  let third = Eio.Fiber.fork_promise ~sw (fun () -> prompt client session_id "hang") in
  (match Eio.Time.with_timeout clock 2.0 (fun () -> Ok (Eio.Promise.await_exn third)) with
  | Ok result -> Alcotest.failf "the next turn ended with another's result: %s"
                   (match result with Ok r -> Acp.string_of_stop_reason r | Error _ -> "an error")
  | Error `Timeout -> ());
  ok (Acp_client.cancel client ~session_id);
  Alcotest.check stop_reason "the next turn, cancelled" Acp.Cancelled (ok (Eio.Promise.await_exn third))

(* Starts a turn that never ends, calls [stop], and checks that the adapter
   exits cleanly and kills its Claude. *)
let stops_with_claude ~pid_file ~sw ~clock ~proc client stop =
  let session_id = ok (Acp_client.new_session client ~cwd:(Sys.getcwd ()) ()) in
  let _turn = Eio.Fiber.fork_promise ~sw (fun () -> prompt client session_id "hang") in
  Eio.Time.sleep clock 0.2;
  let claude_pid = int_of_string (In_channel.with_open_text pid_file input_line) in
  stop ();
  (match Eio.Time.with_timeout clock 2.0 (fun () -> Ok (Eio.Process.await proc)) with
  | Ok (`Exited 0) -> ()
  | Ok (`Exited n) -> Alcotest.failf "adapter exited with %d" n
  | Ok (`Signaled n) -> Alcotest.failf "adapter killed by signal %d" n
  | Error `Timeout -> Alcotest.fail "adapter did not stop");
  (* Gone, or a zombie waiting for init to reap it. *)
  let dead () =
    match Unix.kill claude_pid 0 with
    | () -> (
        match
          In_channel.with_open_text
            (Printf.sprintf "/proc/%d/stat" claude_pid)
            In_channel.input_all
        with
        | stat -> (
            match String.rindex_opt stat ')' with
            | Some i -> String.length stat > i + 2 && stat.[i + 2] = 'Z'
            | None -> false)
        | exception Sys_error _ -> true)
    | exception Unix.Unix_error (Unix.ESRCH, _, _) -> true
  in
  let rec wait n =
    if dead () then ()
    else if n = 0 then Alcotest.fail "Claude still running"
    else (
      Eio.Time.sleep clock 0.05;
      wait (n - 1))
  in
  wait 40;
  Sys.remove pid_file

(* SIGTERM stops the adapter cleanly, killing the Claude process of a
   running turn. *)
let test_sigterm () =
  let pid_file = Filename.temp_file "fake-claude" ".pid" in
  Unix.putenv "FAKE_CLAUDE_PID_FILE" pid_file;
  with_adapter @@ fun ~sw ~clock ~proc ~close_stdin:_ client ->
  stops_with_claude ~pid_file ~sw ~clock ~proc client (fun () ->
      Eio.Process.signal proc Sys.sigterm)

(* Losing the client (its end of our stdin closes, as when agentd dies)
   also stops the adapter and its Claude. *)
let test_client_gone () =
  let pid_file = Filename.temp_file "fake-claude" ".pid" in
  Unix.putenv "FAKE_CLAUDE_PID_FILE" pid_file;
  with_adapter @@ fun ~sw ~clock ~proc ~close_stdin client ->
  stops_with_claude ~pid_file ~sw ~clock ~proc client close_stdin

(* 5czy1k4d D: the wrapper that starts Claude in its session's cgroup
   refuses, with 125 and nothing executed, a bad command line or a cgroup
   it cannot enter. *)
let test_enter_cgroup_refuses () =
  let marker = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "enter-cgroup-%d" (Unix.getpid ())) in
  let touch = [ "--"; "touch"; marker ] in
  let status args =
    let devnull = Unix.openfile "/dev/null" [ Unix.O_WRONLY ] 0 in
    let pid =
      Unix.create_process (executable "claude_adapter")
        (Array.of_list (executable "claude_adapter" :: "enter-cgroup" :: args))
        Unix.stdin devnull devnull
    in
    Unix.close devnull;
    snd (Unix.waitpid [] pid)
  in
  List.iter
    (fun args ->
      Alcotest.(check bool) (String.concat " " args ^ ": 125") true (status args = Unix.WEXITED 125);
      Alcotest.(check bool) "nothing executed" false (Sys.file_exists marker))
    [ []; [ "/nonexistent-cgroup" ]; [ "/nonexistent-cgroup"; "touch"; marker ]; "/nonexistent-cgroup" :: touch; [ "/nonexistent-cgroup"; "--" ] ]

(* ABSCIND_CGROUP naming a cgroup the adapter is not in: session cgroups
   are off, and Claude is started as without them. *)
let test_cgroup_not_ours () =
  let record = Filename.temp_file "fake-claude" ".record" in
  Unix.putenv "FAKE_CLAUDE_RECORD" record;
  Unix.putenv "ABSCIND_CGROUP" "/sys/fs/cgroup/not-ours";
  Fun.protect
    ~finally:(fun () ->
      Unix.putenv "FAKE_CLAUDE_RECORD" "";
      Unix.putenv "ABSCIND_CGROUP" "";
      Sys.remove record)
  @@ fun () ->
  with_adapter @@ fun ~sw:_ ~clock:_ ~proc:_ ~close_stdin:_ client ->
  let session_id = ok (Acp_client.new_session client ~cwd:(Sys.getcwd ()) ()) in
  Alcotest.check stop_reason "a turn" Acp.End_turn (ok (prompt client session_id "hello"));
  let args = List.hd (String.split_on_char '\n' (In_channel.with_open_bin record In_channel.input_all)) in
  Alcotest.(check bool) "Claude itself, not the wrapper" true (String.starts_with ~prefix:"-p " args)

let () =
  Alcotest.run "claude-adapter"
    [
      ( "fake-claude",
        [
          Alcotest.test_case "prompt and tool mapping" `Quick test_adapter;
          Alcotest.test_case "permission through agentd" `Quick
            test_permission_via_agentd;
        ] );
      ( "adapter",
        [
          Alcotest.test_case "Claude crashing mid-turn" `Quick test_crash;
          Alcotest.test_case "crash with --no-restart" `Quick test_crash_no_restart;
          Alcotest.test_case "no Claude is started while the adapter ends" `Quick test_no_start_while_ending;
          Alcotest.test_case "a Claude whose output ends, and that does not" `Quick test_mute_no_restart;
          Alcotest.test_case "a failed spawn leaks nothing" `Quick test_failed_spawn;
          Alcotest.test_case "MCP servers as --mcp-config" `Quick test_mcp_config;
          Alcotest.test_case "the model as a config option" `Quick (test_model_option ?extra:None);
          (* Relay mode: Claude ending ends the adapter, unless we stopped it. *)
          Alcotest.test_case "the model, with --no-restart" `Quick (test_model_option ~extra:[ "--no-restart" ]);
          Alcotest.test_case "session/load and session/resume" `Quick test_reopen;
          Alcotest.test_case "permission prompts" `Quick test_permission;
          Alcotest.test_case "cancel interrupts" `Quick test_cancel_interrupts;
          Alcotest.test_case "cancel while Claude starts" `Quick test_cancel_while_starting;
          Alcotest.test_case "cancel ignored, then prompt at once" `Quick
            test_cancel_then_prompt;
          Alcotest.test_case "SIGTERM" `Quick test_sigterm;
          Alcotest.test_case "client gone" `Quick test_client_gone;
        ] );
      ( "cgroups",
        [
          Alcotest.test_case "enter-cgroup refuses" `Quick test_enter_cgroup_refuses;
          Alcotest.test_case "ABSCIND_CGROUP not ours: off" `Quick test_cgroup_not_ours;
        ] );
    ]
