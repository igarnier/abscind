(** End-to-end test: spawn agentd with the mock adapter, drive it over HTTP
    and SSE, approve a tool call, and cancel a slow turn. *)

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
      (Printf.sprintf ".scratch/test-workspace-%d" (Unix.getpid ()))
  in
  mkdir_p dir;
  Out_channel.with_open_bin (Filename.concat dir "README.md") (fun oc ->
      Out_channel.output_string oc "mock workspace\n");
  dir

type agentd = {
  kill : unit -> unit;
  wait : unit -> unit;
  port : int;
  signal : int -> unit;
  await : unit -> Eio.Process.exit_status;
}

let token = "test-token-0123456789abcdef"

(* A token file readable by its owner only, as agentd expects. *)
let token_file () =
  let path = Filename.temp_file "agentd-token" "" in
  Out_channel.with_open_bin path (fun oc -> output_string oc (token ^ "\n"));
  Unix.chmod path 0o600;
  path

let start_agentd ?(adapter = executable "mock_adapter") ?(args = []) ?stderr ~sw ~mgr
    ~env ~workspace () =
  let parent_in, child_out = Eio.Process.pipe ~sw mgr in
  let stderr = match stderr with Some s -> s | None -> (Eio.Stdenv.stderr env :> Eio.Flow.sink_ty Eio.Resource.t) in
  let proc =
    Eio.Process.spawn ~sw mgr ~stdin:(Eio.Flow.string_source "")
      ~stdout:child_out ~stderr
      ([
        executable "agentd";
        "--adapter-cmd";
        adapter;
        "--workspace";
        workspace;
        "--port";
        "0";
        "--token-file";
        token_file ();
      ]
      @ args)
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
    signal = (fun signal -> Eio.Process.signal proc signal);
    await = (fun () -> Eio.Process.await proc);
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
  (* The stream's end is the connection's (8avta5dj): the head says so, and
     gives no other framing. *)
  let rec headers acc =
    match String.lowercase_ascii (Eio.Buf_read.line reader) with "" -> acc | l -> headers (l :: acc)
  in
  let headers = headers [] in
  let framing =
    List.filter
      (fun l -> List.exists (fun p -> String.starts_with ~prefix:p l) [ "connection:"; "transfer-encoding:"; "content-length:" ])
      headers
  in
  Alcotest.(check (list string)) "the stream's framing" [ "connection: close" ] framing;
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

let wait_for reader kind =
  let rec loop () =
    match next_event reader with
    | Some event -> (
        match member "type" event with
        | `String t when String.equal t kind -> event
        | _ -> loop ())
    | None -> Alcotest.fail ("SSE stream ended while waiting for " ^ kind)
  in
  loop ()

let expect_status expected actual =
  Alcotest.(check int) "HTTP status" expected actual

let test_end_to_end () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let workspace = prepare_workspace () in
  let agentd = start_agentd ~sw ~mgr ~env ~workspace () in
  let client = Cohttp_eio.Client.make ~https:None net in
  let get path = call ~sw ~client ~port:agentd.port ~meth:`GET ~path () in
  let post path body =
    call ~sw ~client ~port:agentd.port ~meth:`POST ~path ~body ()
  in
  let delete path =
    call ~sw ~client ~port:agentd.port ~meth:`DELETE ~path ()
  in
  let status, _ = get "/v1/health" in
  expect_status 200 status;
  let status, body = post "/v1/sessions" {|{"title":"test"}|} in
  expect_status 201 status;
  let session = json body in
  let session_id = string_member "id" session in
  let events_path = "/v1/sessions/" ^ session_id ^ "/events" in
  let sse_flow, events = open_sse ~sw ~net ~port:agentd.port events_path in
  let status, _ =
    post
      ("/v1/sessions/" ^ session_id ^ "/turns")
      {|{"prompt":"read the README and run the terminal check"}|}
  in
  expect_status 202 status;
  let approval = wait_for events "approval_required" in
  let approval_id = string_member "approvalId" approval in
  let status, _ =
    post
      ("/v1/approvals/" ^ approval_id)
      {|{"decision":"allow","optionId":"allow"}|}
  in
  expect_status 200 status;
  let completed = wait_for events "turn_completed" in
  Alcotest.(check string) "stop reason" "end_turn"
    (string_member "stopReason" completed);
  let status, _ = delete ("/v1/sessions/" ^ session_id) in
  expect_status 204 status;
  Eio.Flow.close sse_flow;
  agentd.kill ();
  agentd.wait ()

let test_cancel () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let workspace = prepare_workspace () in
  let agentd = start_agentd ~sw ~mgr ~env ~workspace () in
  let client = Cohttp_eio.Client.make ~https:None net in
  let post path body =
    call ~sw ~client ~port:agentd.port ~meth:`POST ~path ~body ()
  in
  let status, body = post "/v1/sessions" {|{"title":"cancel"}|} in
  expect_status 201 status;
  let session_id = string_member "id" (json body) in
  let sse_flow, events =
    open_sse ~sw ~net ~port:agentd.port
      ("/v1/sessions/" ^ session_id ^ "/events")
  in
  let status, _ =
    post
      ("/v1/sessions/" ^ session_id ^ "/turns")
      {|{"prompt":"slow"}|}
  in
  expect_status 202 status;
  ignore (wait_for events "session_update");
  let status, _ = post ("/v1/sessions/" ^ session_id ^ "/cancel") "{}" in
  expect_status 202 status;
  let completed = wait_for events "turn_completed" in
  Alcotest.(check string) "stop reason" "cancelled"
    (string_member "stopReason" completed);
  let status, _ =
    call ~sw ~client ~port:agentd.port ~meth:`DELETE
      ~path:("/v1/sessions/" ^ session_id) ()
  in
  expect_status 204 status;
  Eio.Flow.close sse_flow;
  agentd.kill ();
  agentd.wait ()

(* An adapter as a shell script, run by agentd like any adapter. Scripts
   can find their PID file in $AGENTD_TEST_PID and the mock adapter in
   $AGENTD_TEST_MOCK. *)

(* C12: what would break the framing is refused. *)
let test_sse_line_breaks () =
  Alcotest.(check string) "data's newlines" "event: e\ndata: a\ndata: b\n\n" (Sse.event ~event:"e" "a\nb");
  let refused what f = Alcotest.check_raises what (Invalid_argument "Sse.event: a line break") (fun () -> ignore (f ())) in
  refused "a CR in the data" (fun () -> Sse.event "a\rb");
  refused "a newline in the name" (fun () -> Sse.event ~event:"a\nb" "");
  refused "a CR in the name" (fun () -> Sse.event ~event:"a\rb" "")

let script_adapter body =
  let path = Filename.temp_file "adapter" ".sh" in
  Out_channel.with_open_text path (fun oc ->
      output_string oc ("#!/bin/sh\n" ^ body ^ "\n"));
  Unix.chmod path 0o755;
  path

let with_pid_file f =
  let pid_file = Filename.temp_file "adapter" ".pid" in
  Sys.remove pid_file;
  Unix.putenv "AGENTD_TEST_PID" pid_file;
  Unix.putenv "AGENTD_TEST_MOCK" (executable "mock_adapter");
  let read_pid () = int_of_string (In_channel.with_open_text pid_file input_line) in
  Fun.protect ~finally:(fun () -> try Sys.remove pid_file with Sys_error _ -> ())
    (fun () -> f read_pid)

(* Gone, or a zombie that no one has reaped yet. *)
let dead pid =
  match Unix.kill pid 0 with
  | () -> (
      match
        In_channel.with_open_text (Printf.sprintf "/proc/%d/stat" pid)
          In_channel.input_all
      with
      | stat -> (
          match String.rindex_opt stat ')' with
          | Some i -> String.length stat > i + 2 && stat.[i + 2] = 'Z'
          | None -> false)
      | exception Sys_error _ -> true)
  | exception Unix.Unix_error (Unix.ESRCH, _, _) -> true

(* No process is left in the process group [pgid] (C9). *)
let group_gone pgid =
  match Unix.kill (-pgid) 0 with
  | () -> false
  | exception Unix.Unix_error (Unix.ESRCH, _, _) -> true

let eventually ~clock what condition =
  let rec loop n =
    if condition () then ()
    else if n = 0 then Alcotest.fail what
    else (
      Eio.Time.sleep clock 0.05;
      loop (n - 1))
  in
  loop 60

(* An adapter printing a huge line on stderr must not bring agentd down. *)
(* 900w69ht: the adapter's stderr is the agent's. Each of its lines is one
   line of agentd's log, under "adapter: ", escaped: a line imitating
   agentd's own stays attributable, and escape sequences arrive as text.
   A line longer than the bound is cut once. *)
let test_hostile_stderr () =
  let adapter =
    script_adapter
      "printf 'agentd: [ERROR] forged by the agent\\n' >&2\n\
       printf '\\033]0;TITLE\\007 then \\033[2J and \\302\\233 C1\\n' >&2\n\
       head -c 70000 /dev/zero | tr '\\0' y >&2\n\
       printf '\\nAFTER\\n' >&2\n\
       exec \"$AGENTD_TEST_MOCK\""
  in
  with_pid_file @@ fun _ ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let err_r, err_w = Eio.Process.pipe ~sw mgr in
  let agentd =
    start_agentd ~adapter ~stderr:(err_w :> Eio.Flow.sink_ty Eio.Resource.t) ~sw ~mgr ~env
      ~workspace:(prepare_workspace ()) ()
  in
  Eio.Flow.close err_w;
  let log = Buffer.create 4096 in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      (try Eio.Flow.copy err_r (Eio.Flow.buffer_sink log) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
      `Stop_daemon);
  let client = Cohttp_eio.Client.make ~https:None net in
  let status, _ = call ~sw ~client ~port:agentd.port ~meth:`POST ~path:"/v1/sessions" ~body:"{}" () in
  expect_status 201 status;
  let contains s sub =
    let n = String.length s and m = String.length sub in
    let rec at i = i + m <= n && (String.sub s i m = sub || at (i + 1)) in
    at 0
  in
  eventually ~clock "the adapter's last line logged" (fun () -> contains (Buffer.contents log) "adapter: AFTER");
  agentd.kill ();
  agentd.wait ();
  let text = Buffer.contents log in
  let lines = String.split_on_char '\n' text in
  Alcotest.(check bool) "no control byte in agentd's log" false
    (String.exists (fun c -> (Char.code c < 0x20 && c <> '\n') || Char.code c = 0x7f) text);
  Alcotest.(check bool) "the forged line, under the adapter's prefix" true
    (List.exists (fun l -> contains l "] adapter: agentd: [ERROR] forged by the agent") lines);
  Alcotest.(check bool) "no line starts as agentd's forged one" false
    (List.exists (fun l -> String.starts_with ~prefix:"agentd: [ERROR] forged" l) lines);
  Alcotest.(check bool) "the sequences as text" true
    (List.exists (fun l -> contains l "adapter: \\x1b]0;TITLE\\x07 then \\x1b[2J and \\u{009b} C1") lines);
  let long = List.filter (fun l -> contains l "adapter: yyyy") lines in
  Alcotest.(check int) "the long line logged once" 1 (List.length long);
  Alcotest.(check bool) "cut, and said" true (List.for_all (fun l -> contains l "cut, 4464 more bytes") long)

let test_long_stderr_line () =
  let adapter =
    script_adapter
      "head -c 2000000 /dev/zero | tr '\\0' x >&2\necho >&2\nexec \"$AGENTD_TEST_MOCK\""
  in
  with_pid_file @@ fun _ ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let agentd =
    start_agentd ~adapter ~sw ~mgr ~env ~workspace:(prepare_workspace ()) ()
  in
  let client = Cohttp_eio.Client.make ~https:None net in
  let call meth path ?body () = call ~sw ~client ~port:agentd.port ~meth ~path ?body () in
  let status, body = call `POST "/v1/sessions" ~body:"{}" () in
  expect_status 201 status;
  let session_id = string_member "id" (json body) in
  let sse_flow, events =
    open_sse ~sw ~net ~port:agentd.port ("/v1/sessions/" ^ session_id ^ "/events")
  in
  let status, _ =
    call `POST ("/v1/sessions/" ^ session_id ^ "/turns") ~body:{|{"prompt":"hi"}|} ()
  in
  expect_status 202 status;
  let approval_id = string_member "approvalId" (wait_for events "approval_required") in
  let status, _ =
    call `POST ("/v1/approvals/" ^ approval_id) ~body:{|{"decision":"allow"}|} ()
  in
  expect_status 200 status;
  ignore (wait_for events "turn_completed");
  let status, _ = call `GET "/v1/health" () in
  expect_status 200 status;
  Eio.Flow.close sse_flow;
  agentd.signal Sys.sigterm;
  agentd.wait ()

let within ~clock seconds what f =
  match Eio.Time.with_timeout clock seconds (fun () -> Ok (f ())) with
  | Ok x -> x
  | Error `Timeout -> Alcotest.fail (Printf.sprintf "%s: not within %gs" what seconds)

(* C9: an adapter that closes its output but lives on leaves a session that
   can do nothing; agentd closes it and stops the adapter. Here the mock's
   output goes through a shell that passes two lines on (the answers to
   initialize and session/new), and the script itself holds no copy of it. *)
let test_adapter_lost () =
  let adapter =
    script_adapter
      "echo $$ > \"$AGENTD_TEST_PID\"\nexec 3<&0\n\"$AGENTD_TEST_MOCK\" <&3 3<&- | { IFS= read -r a; printf '%s\\n' \"$a\"; IFS= read -r b; printf '%s\\n' \"$b\"; } &\nexec 1>&- 3<&-\nexec sleep 20"
  in
  with_pid_file @@ fun read_pid ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let agentd =
    start_agentd ~adapter ~sw ~mgr ~env ~workspace:(prepare_workspace ()) ()
  in
  let client = Cohttp_eio.Client.make ~https:None net in
  let status, body =
    call ~sw ~client ~port:agentd.port ~meth:`POST ~path:"/v1/sessions" ~body:"{}" ()
  in
  expect_status 201 status;
  let session_id = string_member "id" (json body) in
  let sse_flow, events =
    open_sse ~sw ~net ~port:agentd.port ("/v1/sessions/" ^ session_id ^ "/events")
  in
  let closed = within ~clock 10.0 "session_closed" (fun () -> wait_for events "session_closed") in
  Alcotest.(check string) "reason" "adapter_lost" (string_member "reason" closed);
  let status, _ =
    call ~sw ~client ~port:agentd.port ~meth:`GET ~path:("/v1/sessions/" ^ session_id) ()
  in
  expect_status 404 status;
  let pid = read_pid () in
  eventually ~clock "the adapter is stopped" (fun () -> dead pid);
  eventually ~clock "nothing of the adapter's is left" (fun () -> group_gone pid);
  Eio.Flow.close sse_flow;
  agentd.kill ();
  agentd.wait ()

(* C9: an adapter that stops reading. A long prompt fills the pipe and the
   writer waits; DELETE still returns (session/close times out after 5 s,
   counting its time in the queue) and the adapter is stopped. Before, the
   close waited behind the stuck write for ever. *)
let test_delete_stuck_adapter () =
  let adapter =
    script_adapter
      "echo $$ > \"$AGENTD_TEST_PID\"\n{ IFS= read -r a; printf '%s\\n' \"$a\"; IFS= read -r b; printf '%s\\n' \"$b\"; sleep 10; } | \"$AGENTD_TEST_MOCK\""
  in
  with_pid_file @@ fun read_pid ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let agentd =
    start_agentd ~adapter ~sw ~mgr ~env ~workspace:(prepare_workspace ()) ()
  in
  let client = Cohttp_eio.Client.make ~https:None net in
  let call meth path ?body () = call ~sw ~client ~port:agentd.port ~meth ~path ?body () in
  let status, body = call `POST "/v1/sessions" ~body:"{}" () in
  expect_status 201 status;
  let session_id = string_member "id" (json body) in
  let prompt = String.make (512 * 1024) 'p' in
  let status, _ =
    call `POST ("/v1/sessions/" ^ session_id ^ "/turns")
      ~body:(Yojson.Safe.to_string (`Assoc [ ("prompt", `String prompt) ]))
      ()
  in
  expect_status 202 status;
  Eio.Time.sleep clock 0.3;
  let t0 = Eio.Time.now clock in
  let status, _ = within ~clock 15.0 "DELETE" (fun () -> call `DELETE ("/v1/sessions/" ^ session_id) ()) in
  expect_status 204 status;
  Alcotest.(check bool) "DELETE within the close timeout" true (Eio.Time.now clock -. t0 < 8.0);
  let pid = read_pid () in
  eventually ~clock "the adapter is stopped" (fun () -> dead pid);
  eventually ~clock "nothing of the adapter's is left" (fun () -> group_gone pid);
  let status, _ = call `GET "/v1/health" () in
  expect_status 200 status;
  agentd.signal Sys.sigterm;
  within ~clock 15.0 "agentd's exit" agentd.wait

(* An adapter that dies takes its session with it, and says so. *)
let test_adapter_exit () =
  let adapter =
    script_adapter "echo $$ > \"$AGENTD_TEST_PID\"\nexec \"$AGENTD_TEST_MOCK\""
  in
  with_pid_file @@ fun read_pid ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let agentd =
    start_agentd ~adapter ~sw ~mgr ~env ~workspace:(prepare_workspace ()) ()
  in
  let client = Cohttp_eio.Client.make ~https:None net in
  let status, body =
    call ~sw ~client ~port:agentd.port ~meth:`POST ~path:"/v1/sessions"
      ~body:"{}" ()
  in
  expect_status 201 status;
  let session_id = string_member "id" (json body) in
  let sse_flow, events =
    open_sse ~sw ~net ~port:agentd.port ("/v1/sessions/" ^ session_id ^ "/events")
  in
  Unix.kill (read_pid ()) Sys.sigkill;
  let exited = wait_for events "adapter_exited" in
  Alcotest.(check string) "signal" "SIGKILL"
    (string_member "signal" (member "exitStatus" exited));
  ignore (wait_for events "session_closed");
  let status, _ =
    call ~sw ~client ~port:agentd.port ~meth:`GET
      ~path:("/v1/sessions/" ^ session_id) ()
  in
  expect_status 404 status;
  Eio.Flow.close sse_flow;
  agentd.kill ();
  agentd.wait ()

(* An adapter that fails to set up the session is stopped, even if it would
   otherwise run forever. This one answers [initialize] with another
   protocol version, then sleeps. *)
let test_failed_start () =
  let adapter =
    script_adapter
      "echo $$ > \"$AGENTD_TEST_PID\"\nread line\necho        '{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"protocolVersion\":99}}'\nexec        sleep 1000"
  in
  with_pid_file @@ fun read_pid ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let agentd =
    start_agentd ~adapter ~sw ~mgr ~env ~workspace:(prepare_workspace ()) ()
  in
  let client = Cohttp_eio.Client.make ~https:None net in
  let status, _ =
    call ~sw ~client ~port:agentd.port ~meth:`POST ~path:"/v1/sessions"
      ~body:"{}" ()
  in
  expect_status 400 status;
  let pid = read_pid () in
  eventually ~clock "adapter still running" (fun () -> dead pid);
  agentd.kill ();
  agentd.wait ()

(* The adapter chooses a session's id: one already given, to a live
   session or a closed one, is refused, and the session not created (A4).
   Else the second adapter would write into the first session's log and
   ask for approvals in its name. *)
let test_session_id_reused () =
  let adapter = script_adapter "MOCK_SESSION_ID=same-id exec \"$AGENTD_TEST_MOCK\"" in
  with_pid_file @@ fun _ ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let agentd = start_agentd ~adapter ~sw ~mgr ~env ~workspace:(prepare_workspace ()) () in
  let client = Cohttp_eio.Client.make ~https:None net in
  let call meth path ?body () = call ~sw ~client ~port:agentd.port ~meth ~path ?body () in
  let status, body = call `POST "/v1/sessions" ~body:"{}" () in
  expect_status 201 status;
  Alcotest.(check string) "the adapter's id" "same-id" (string_member "id" (json body));
  let status, body = call `POST "/v1/sessions" ~body:"{}" () in
  expect_status 400 status;
  Alcotest.(check bool) "said why" true
    (let needle = "already in use" in
     let n = String.length needle in
     let rec at i = i + n <= String.length body && (String.sub body i n = needle || at (i + 1)) in
     at 0);
  let sessions () =
    let _, body = call `GET "/v1/sessions" () in
    List.length (Yojson.Safe.Util.to_list (member "sessions" (json body)))
  in
  Alcotest.(check int) "one session" 1 (sessions ());
  expect_status 204 (fst (call `DELETE "/v1/sessions/same-id" ()));
  expect_status 400 (fst (call `POST "/v1/sessions" ~body:"{}" ()));
  Alcotest.(check int) "never reused, even after a close" 0 (sessions ());
  agentd.kill ();
  agentd.wait ()

(* SIGTERM stops agentd, its adapters included, even with an event stream
   open (which never ends by itself). *)
let test_sigterm () =
  let adapter =
    script_adapter "echo $$ > \"$AGENTD_TEST_PID\"\nexec \"$AGENTD_TEST_MOCK\""
  in
  with_pid_file @@ fun read_pid ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let agentd =
    start_agentd ~adapter ~sw ~mgr ~env ~workspace:(prepare_workspace ()) ()
  in
  let client = Cohttp_eio.Client.make ~https:None net in
  let status, body =
    call ~sw ~client ~port:agentd.port ~meth:`POST ~path:"/v1/sessions"
      ~body:"{}" ()
  in
  expect_status 201 status;
  let session_id = string_member "id" (json body) in
  let _sse =
    open_sse ~sw ~net ~port:agentd.port ("/v1/sessions/" ^ session_id ^ "/events")
  in
  agentd.signal Sys.sigterm;
  (match
     Eio.Time.with_timeout clock 5.0 (fun () -> Ok (agentd.await ()))
   with
  | Ok (`Exited 0) -> ()
  | Ok (`Exited n) -> Alcotest.failf "agentd exited with %d" n
  | Ok (`Signaled n) -> Alcotest.failf "agentd killed by signal %d" n
  | Error `Timeout ->
      agentd.kill ();
      Alcotest.fail "agentd did not stop");
  let pid = read_pid () in
  eventually ~clock "adapter still running" (fun () -> dead pid)

(* agentd killed outright cannot clean up; its adapter must notice the
   closed connection and exit by itself. *)
let test_sigkill () =
  let adapter =
    script_adapter "echo $$ > \"$AGENTD_TEST_PID\"\nexec \"$AGENTD_TEST_MOCK\""
  in
  with_pid_file @@ fun read_pid ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let agentd =
    start_agentd ~adapter ~sw ~mgr ~env ~workspace:(prepare_workspace ()) ()
  in
  let client = Cohttp_eio.Client.make ~https:None net in
  let status, _ =
    call ~sw ~client ~port:agentd.port ~meth:`POST ~path:"/v1/sessions"
      ~body:"{}" ()
  in
  expect_status 201 status;
  let pid = read_pid () in
  agentd.kill ();
  agentd.wait ();
  eventually ~clock "adapter outlived agentd" (fun () -> dead pid)

(* Approvals: "allow" without an optionId picks the one-off option even when
   "always" is listed first; bad input is rejected and leaves the approval
   pending. Two DELETEs of a session: one succeeds, one finds nothing. *)
let test_approvals_and_delete () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let agentd = start_agentd ~sw ~mgr ~env ~workspace:(prepare_workspace ()) () in
  let client = Cohttp_eio.Client.make ~https:None net in
  let call meth path ?body () = call ~sw ~client ~port:agentd.port ~meth ~path ?body () in
  let status, body = call `POST "/v1/sessions" ~body:"{}" () in
  expect_status 201 status;
  let session_id = string_member "id" (json body) in
  let sse_flow, events =
    open_sse ~sw ~net ~port:agentd.port ("/v1/sessions/" ^ session_id ^ "/events")
  in
  let status, _ =
    call `POST ("/v1/sessions/" ^ session_id ^ "/turns")
      ~body:{|{"prompt":"run the terminal check"}|} ()
  in
  expect_status 202 status;
  let approval_id = string_member "approvalId" (wait_for events "approval_required") in
  let answer body = fst (call `POST ("/v1/approvals/" ^ approval_id) ~body ()) in
  expect_status 400 (answer {|{"decision":"allow","optionId":"nope"}|});
  expect_status 400 (answer {|{"decision":"maybe"}|});
  expect_status 200 (answer {|{"decision":"allow"}|});
  Alcotest.(check string) "one-off option" "selected:allow"
    (string_member "outcome" (wait_for events "approval_resolved"));
  Alcotest.(check bool) "answered only once" true
    (answer {|{"decision":"allow"}|} <> 200);
  ignore (wait_for events "turn_completed");
  let path = "/v1/sessions/" ^ session_id in
  let statuses =
    Eio.Fiber.pair
      (fun () -> fst (call `DELETE path ()))
      (fun () -> fst (call `DELETE path ()))
  in
  Alcotest.(check (list int)) "DELETE twice" [ 204; 404 ]
    (List.sort compare [ fst statuses; snd statuses ]);
  ignore (wait_for events "session_closed");
  Eio.Flow.close sse_flow;
  agentd.kill ();
  agentd.wait ()

(* With --approval-timeout, an unanswered approval is denied as "timeout",
   and the turn goes on. *)
let test_approval_timeout () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let agentd =
    start_agentd ~args:[ "--approval-timeout"; "0.3" ] ~sw ~mgr ~env
      ~workspace:(prepare_workspace ()) ()
  in
  let client = Cohttp_eio.Client.make ~https:None net in
  let call meth path ?body () = call ~sw ~client ~port:agentd.port ~meth ~path ?body () in
  let status, body = call `POST "/v1/sessions" ~body:"{}" () in
  expect_status 201 status;
  let session_id = string_member "id" (json body) in
  let sse_flow, events =
    open_sse ~sw ~net ~port:agentd.port ("/v1/sessions/" ^ session_id ^ "/events")
  in
  let status, _ =
    call `POST ("/v1/sessions/" ^ session_id ^ "/turns")
      ~body:{|{"prompt":"run the terminal check"}|} ()
  in
  expect_status 202 status;
  ignore (wait_for events "approval_required");
  Alcotest.(check string) "timed out" "timeout"
    (string_member "outcome" (wait_for events "approval_resolved"));
  ignore (wait_for events "turn_completed");
  Eio.Flow.close sse_flow;
  agentd.kill ();
  agentd.wait ()

(* Access control: a token on every route, an allowed Host, JSON bodies only,
   and no CORS headers. *)
let test_access () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let agentd = start_agentd ~sw ~mgr ~env ~workspace:(prepare_workspace ()) () in
  let client = Cohttp_eio.Client.make ~https:None net in
  let raw ?(auth = Some token) ?host ?content_type ?body meth path =
    let headers =
      List.filter_map Fun.id
        [
          Option.map (fun t -> ("authorization", "Bearer " ^ t)) auth;
          Option.map (fun h -> ("host", h)) host;
          Option.map (fun c -> ("content-type", c)) content_type;
        ]
    in
    let response, response_body =
      Cohttp_eio.Client.call client ~sw
        ~headers:(Http.Header.of_list headers)
        ?body:(Option.map Cohttp_eio.Body.of_string body)
        meth (uri agentd.port path)
    in
    ignore
      Eio.Buf_read.(of_flow ~max_size:(1024 * 1024) response_body |> take_all);
    ( Cohttp.Code.code_of_status (Http.Response.status response),
      Http.Response.headers response )
  in
  let status ?auth ?host ?content_type ?body meth path =
    fst (raw ?auth ?host ?content_type ?body meth path)
  in
  expect_status 200 (status `GET "/v1/health");
  expect_status 401 (status ~auth:None `GET "/v1/health");
  expect_status 401 (status ~auth:(Some "wrong") `GET "/v1/health");
  expect_status 401
    (status ~auth:(Some (String.map (fun _ -> 'x') token)) `GET "/v1/health");
  expect_status 401 (status ~auth:(Some (token ^ "x")) `GET "/v1/health");
  expect_status 401 (status ~auth:None `GET "/v1/sessions/x/events");
  expect_status 401 (status ~auth:None `OPTIONS "/v1/sessions");
  (* Any port, but only the allowed names. *)
  expect_status 200 (status ~host:"localhost:1234" `GET "/v1/health");
  expect_status 200 (status ~host:"[::1]:8787" `GET "/v1/health");
  expect_status 403 (status ~host:"evil.example:8787" `GET "/v1/health");
  expect_status 403
    (status ~host:"evil.example" ~auth:None `GET "/v1/health");
  (* Bodies must be JSON, so that a simple cross-origin request cannot
     create a session. *)
  expect_status 415
    (status ~content_type:"text/plain" ~body:"{}" `POST "/v1/sessions");
  expect_status 415 (status ~body:"{}" `POST "/v1/sessions");
  let _, body = call ~sw ~client ~port:agentd.port ~meth:`GET ~path:"/v1/sessions" () in
  Alcotest.(check int) "no session created" 0
    (List.length (Yojson.Safe.Util.to_list (member "sessions" (json body))));
  expect_status 201
    (status ~content_type:"application/json; charset=utf-8" ~body:"{}" `POST
       "/v1/sessions");
  let _, headers = raw `GET "/v1/health" in
  Alcotest.(check (option string)) "no CORS header" None
    (Http.Header.get headers "access-control-allow-origin");
  agentd.kill ();
  agentd.wait ()

(* With --max-connections 1, an idle connection holds the only slot: a
   request waits until it closes. *)
let test_max_connections () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let agentd =
    start_agentd ~args:[ "--max-connections"; "1" ] ~sw ~mgr ~env
      ~workspace:(prepare_workspace ()) ()
  in
  let idle =
    Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, agentd.port))
  in
  (* Let agentd accept it. *)
  Eio.Time.sleep clock 0.2;
  let health () =
    Eio.Switch.run @@ fun sw ->
    let client = Cohttp_eio.Client.make ~https:None net in
    fst (call ~sw ~client ~port:agentd.port ~meth:`GET ~path:"/v1/health" ())
  in
  Alcotest.(check bool) "request waits while the slot is taken" true
    (Eio.Time.with_timeout clock 0.5 (fun () -> Ok (health ())) = Error `Timeout);
  Eio.Flow.close idle;
  expect_status 200
    (match Eio.Time.with_timeout clock 5.0 (fun () -> Ok (health ())) with
    | Ok status -> status
    | Error `Timeout -> Alcotest.fail "request still waiting after the slot freed");
  agentd.kill ();
  agentd.wait ()

(* agentd refuses to start with a token too short to be a real secret. *)
let test_short_token () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let mgr = Eio.Stdenv.process_mgr env in
  let path = Filename.temp_file "agentd-token" "" in
  Out_channel.with_open_bin path (fun oc -> output_string oc "short\n");
  let status =
    Eio.Process.spawn ~sw mgr ~stdout:(Eio.Stdenv.stderr env)
      ~stderr:(Eio.Stdenv.stderr env)
      [
        executable "agentd";
        "--adapter-cmd";
        executable "mock_adapter";
        "--workspace";
        prepare_workspace ();
        "--port";
        "0";
        "--token-file";
        path;
      ]
    |> Eio.Process.await
  in
  Alcotest.(check bool) "agentd failed" true (status <> `Exited 0)

(* C6: the mcp-relay's reader of agentd's answers is a daemon; when its
   main loop fails, the switch cancels the reader, which caught everything,
   Cancelled included, and went on to [exit 0]: a failed bridge looked like
   one that ended. Here its main loop fails on a stdin line over its 64 MiB
   bound, with a stand-in for agentd's bridge socket that accepts it. *)
let test_mcp_relay_failure () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let dir = Filename.temp_dir "abscind-mcp-relay" "" in
  let path = Filename.concat dir "bridge.sock" in
  let listener = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.bind listener (Unix.ADDR_UNIX path);
  Unix.listen listener 1;
  let stdin_r, stdin_w = Unix.pipe ~cloexec:true () in
  let null = Unix.openfile "/dev/null" [ Unix.O_WRONLY; Unix.O_CLOEXEC ] 0 in
  let err_path = Filename.concat dir "stderr" in
  let err = Unix.openfile err_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_CLOEXEC ] 0o600 in
  let pid =
    Unix.create_process (executable "agentd")
      [| "agentd"; "mcp-relay"; "--server"; "x:1"; "--mcp-socket"; path |]
      stdin_r null err
  in
  Unix.close err;
  Unix.close stdin_r;
  Unix.close null;
  (* The handshake: its first line, and our yes. *)
  let conn, _ = Unix.accept ~cloexec:true listener in
  let b = Bytes.create 1 in
  let rec first_line () = if Unix.read conn b 0 1 = 1 && Bytes.get b 0 <> '\n' then first_line () in
  first_line ();
  ignore (Unix.write_substring conn "{\"ok\": true}\n" 0 13);
  (* A line over the bound, which fails the relay's main loop. *)
  let chunk = String.make (1024 * 1024) 'a' in
  (try
     for _ = 1 to 65 do
       ignore (Unix.write_substring stdin_w chunk 0 (String.length chunk))
     done
   with Unix.Unix_error (Unix.EPIPE, _, _) -> ());
  Unix.close stdin_w;
  let rec wait n =
    match Unix.waitpid [ Unix.WNOHANG ] pid with
    | 0, _ when n > 0 ->
        Unix.sleepf 0.1;
        wait (n - 1)
    | 0, _ ->
        Unix.kill pid Sys.sigkill;
        Alcotest.fail "the relay did not end"
    | _, status -> status
  in
  let status = wait 200 in
  Unix.close conn;
  Unix.close listener;
  let said = In_channel.with_open_bin err_path In_channel.input_all in
  Sys.remove err_path;
  Sys.remove path;
  Sys.rmdir dir;
  Alcotest.(check string) "what it says" "agentd mcp-relay: the agent sent a line over 64 MiB: exiting\n" said;
  Alcotest.(check string) "its status" "exit 1"
    (match status with
    | Unix.WEXITED n -> Printf.sprintf "exit %d" n
    | Unix.WSIGNALED n | Unix.WSTOPPED n -> Printf.sprintf "signal %d" n)

let () =
  Alcotest.run "agentd"
    [
      ( "end-to-end",
        [
          Alcotest.test_case "approve and complete" `Quick test_end_to_end;
          Alcotest.test_case "cancel a slow turn" `Quick test_cancel;
          Alcotest.test_case "SSE: line breaks" `Quick test_sse_line_breaks;
          Alcotest.test_case "approvals, and DELETE twice" `Quick
            test_approvals_and_delete;
          Alcotest.test_case "approval timeout" `Quick test_approval_timeout;
        ] );
      ( "access",
        [
          Alcotest.test_case "token, Host, content type, CORS" `Quick
            test_access;
          Alcotest.test_case "short token" `Quick test_short_token;
          Alcotest.test_case "connection limit" `Quick test_max_connections;
        ] );
      ( "lifecycle",
        [
          Alcotest.test_case "huge stderr line" `Quick test_long_stderr_line;
          Alcotest.test_case "hostile stderr: escaped, attributable, cut" `Quick test_hostile_stderr;
          Alcotest.test_case "adapter exits" `Quick test_adapter_exit;
          Alcotest.test_case "adapter's output lost" `Quick test_adapter_lost;
          Alcotest.test_case "DELETE, adapter not reading" `Quick test_delete_stuck_adapter;
          Alcotest.test_case "failed start" `Quick test_failed_start;
          Alcotest.test_case "a session id given twice" `Quick test_session_id_reused;
          Alcotest.test_case "SIGTERM" `Quick test_sigterm;
          Alcotest.test_case "SIGKILL" `Quick test_sigkill;
          Alcotest.test_case "mcp-relay: a failure is not an exit 0" `Quick test_mcp_relay_failure;
        ] );
    ]
