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
    ]
