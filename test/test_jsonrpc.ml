open Jsonrpc

let check_roundtrip message =
  let json = to_json message in
  match of_json json with
  | Ok decoded ->
      Alcotest.(check bool) "round-trip" true (decoded = message)
  | Error message -> Alcotest.fail message

let test_request () =
  check_roundtrip
    (Request
       {
         id = Int 1;
         method_ = "initialize";
         params = `Assoc [ ("protocolVersion", `Int 1) ];
       })

let test_notification () =
  check_roundtrip
    (Notification
       {
         method_ = "session/cancel";
         params = `Assoc [ ("sessionId", `String "s-1") ];
       })

let test_response () =
  check_roundtrip
    (Response { id = String "abc"; result = `Assoc [ ("ok", `Bool true) ] })

let test_error () =
  check_roundtrip
    (Error_response
       {
         id = Int 7;
         error =
           { code = -32601; message = "method not found"; data = None };
       })

let test_invalid_version () =
  match
    of_json
      (`Assoc
        [
          ("jsonrpc", `String "1.0");
          ("id", `Int 1);
          ("method", `String "x");
        ])
  with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "accepted an invalid jsonrpc version"

let test_invalid_id () =
  match
    of_json
      (`Assoc
        [
          ("jsonrpc", `String "2.0");
          ("id", `Bool true);
          ("method", `String "x");
        ])
  with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "accepted a boolean id"

let test_method_not_string () =
  match
    of_json
      (`Assoc
        [
          ("jsonrpc", `String "2.0");
          ("id", `Int 1);
          ("method", `Int 2);
        ])
  with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "accepted a non-string method"

(* A failed write must not leave requests waiting for an answer forever:
   once the connection is gone, every pending request fails. *)
let test_write_failure_fails_pending () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let input_r, input_w = Eio_unix.pipe sw in
  let writes = ref 0 in
  let write _line =
    incr writes;
    if !writes > 1 then failwith "broken pipe"
  in
  let peer =
    Peer.create ~sw ~clock ~name:"test" ~write
      ~input:(Eio.Buf_read.of_flow ~max_size:65536 input_r)
  in
  Peer.start peer;
  let pending =
    Eio.Fiber.fork_promise ~sw (fun () -> Peer.request peer "slow" `Null)
  in
  Alcotest.(check bool) "notify fails" true
    (Result.is_error (Peer.notify peer "note" `Null));
  Eio.Flow.close input_w;
  match
    Eio.Time.with_timeout clock 1.0 (fun () ->
        Ok (Eio.Promise.await_exn pending))
  with
  | Error `Timeout -> Alcotest.fail "pending request never completed"
  | Ok (Ok _) -> Alcotest.fail "pending request succeeded"
  | Ok (Error e) ->
      Alcotest.(check string) "closed" "JSON-RPC connection closed" e.message

let () =
  Alcotest.run "jsonrpc"
    [
      ( "codec",
        [
          Alcotest.test_case "request" `Quick test_request;
          Alcotest.test_case "notification" `Quick test_notification;
          Alcotest.test_case "response" `Quick test_response;
          Alcotest.test_case "error" `Quick test_error;
          Alcotest.test_case "invalid version" `Quick test_invalid_version;
          Alcotest.test_case "invalid id" `Quick test_invalid_id;
          Alcotest.test_case "method not string" `Quick test_method_not_string;
        ] );
      ( "peer",
        [
          Alcotest.test_case "write failure fails pending requests" `Quick
            test_write_failure_fails_pending;
        ] );
    ]
