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

type agentd = { kill : unit -> unit; wait : unit -> unit; port : int }

let start_agentd ~sw ~mgr ~env ~workspace =
  let parent_in, child_out = Eio.Process.pipe ~sw mgr in
  let proc =
    Eio.Process.spawn ~sw mgr ~stdin:(Eio.Flow.string_source "")
      ~stdout:child_out ~stderr:(Eio.Stdenv.stderr env)
      [
        executable "agentd";
        "--adapter-cmd";
        executable "mock_adapter";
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
    match Eio.Buf_read.line reader with
    | "" -> ()
    | _ -> skip_headers ()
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
  let agentd = start_agentd ~sw ~mgr ~env ~workspace in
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
  let agentd = start_agentd ~sw ~mgr ~env ~workspace in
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

let () =
  Alcotest.run "agentd"
    [
      ( "end-to-end",
        [
          Alcotest.test_case "approve and complete" `Quick test_end_to_end;
          Alcotest.test_case "cancel a slow turn" `Quick test_cancel;
        ] );
    ]
