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
      ]
  in
  let reader = Eio.Buf_read.of_flow ~max_size:(1024 * 1024) parent_in in
  let rec wait_ready () =
    match Eio.Buf_read.line reader with
    | line -> (
        match Scanf.sscanf line "AGENTD_READY {\"port\":%d}" (fun port -> port) with
        | port -> port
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
  let headers = Http.Header.of_list [ ("content-type", "application/json") ] in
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
      "GET %s HTTP/1.1\r\nHost: 127.0.0.1\r\nAccept: text/event-stream\r\nConnection: keep-alive\r\n\r\n"
      path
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

let () =
  Alcotest.run "claude-adapter"
    [
      ( "fake-claude",
        [ Alcotest.test_case "prompt and tool mapping" `Quick test_adapter ] );
    ]
