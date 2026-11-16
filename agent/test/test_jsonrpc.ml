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
           { code = Method_not_found; message = "method not found"; data = None };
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
  | Ok (Error Peer.Closed) -> ()
  | Ok (Error failure) ->
      Alcotest.fail ("unexpected failure: " ^ Peer.string_of_failure failure)

(* What the peer answers to raw input lines. The test plays the other side:
   it writes lines to the peer and reads back what the peer writes. *)
let test_invalid_input () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let input_r, input_w = Eio_unix.pipe sw in
  let written = Eio.Stream.create max_int in
  let peer =
    Peer.create ~sw ~clock ~name:"test"
      ~write:(fun line -> Eio.Stream.add written line)
      ~input:(Eio.Buf_read.of_flow ~max_size:65536 input_r)
  in
  Peer.set_request_handler peer (fun _ _ _ -> Ok (`Int 1));
  Peer.start peer;
  let send line = Eio.Flow.copy_string (line ^ "\n") input_w in
  let next () =
    match
      Eio.Time.with_timeout clock 1.0 (fun () -> Ok (Eio.Stream.take written))
    with
    | Ok line -> String.trim line
    | Error `Timeout -> Alcotest.fail "no answer"
  in
  let error id code =
    Printf.sprintf {|{"jsonrpc":"2.0","id":%s,"error":{"code":%d,|} id code
  in
  let starts_with prefix line =
    String.length line >= String.length prefix
    && String.sub line 0 (String.length prefix) = prefix
  in
  let answers name line expected =
    send line;
    let answer = next () in
    if not (starts_with expected answer) then
      Alcotest.failf "%s: expected %s..., got %s" name expected answer
  in
  answers "not JSON" "{nope" (error "null" (-32700));
  answers "batch" {|[{"jsonrpc":"2.0","method":"x"}]|} (error "null" (-32600));
  answers "empty batch" "[]" (error "null" (-32600));
  answers "not an object" "3" (error "null" (-32600));
  answers "bad method, id kept" {|{"jsonrpc":"2.0","id":5,"method":1}|}
    (error "5" (-32600));
  answers "bad version, id kept" {|{"jsonrpc":"1.0","id":"a","method":"x"}|}
    (error {|"a"|} (-32600));
  answers "unusable id" {|{"jsonrpc":"2.0","id":{},"method":"x"}|}
    (error "null" (-32600));
  answers "no method nor result" {|{"jsonrpc":"2.0","id":6}|}
    (error "6" (-32600));
  answers "request with a null id" {|{"jsonrpc":"2.0","id":null,"method":"x"}|}
    {|{"jsonrpc":"2.0","id":null,"result":1}|};
  (* Neither of these is answered: the next line is the answer to the
     request that follows them. *)
  send {|{"jsonrpc":"2.0","id":null,"error":{"code":-32700,"message":"bad"}}|};
  send {|{"jsonrpc":"2.0","id":99,"result":1,"error":{"code":1,"message":"x"}}|};
  answers "nothing for unanswerable messages"
    {|{"jsonrpc":"2.0","id":7,"method":"x"}|}
    {|{"jsonrpc":"2.0","id":7,"result":1}|};
  (* A malformed response to one of our requests fails that request. *)
  let pending =
    Eio.Fiber.fork_promise ~sw (fun () -> Peer.request peer "ask" `Null)
  in
  let id =
    match Yojson.Safe.from_string (next ()) with
    | `Assoc fields -> Yojson.Safe.to_string (List.assoc "id" fields)
    | _ -> Alcotest.fail "request is not an object"
  in
  send
    (Printf.sprintf {|{"jsonrpc":"2.0","id":%s,"result":1,"error":{"code":1,"message":"x"}}|}
       id);
  (match Eio.Promise.await_exn pending with
  | Error (Peer.Bad_result _) -> ()
  | Ok _ -> Alcotest.fail "malformed response accepted"
  | Error failure ->
      Alcotest.fail ("unexpected failure: " ^ Peer.string_of_failure failure));
  Eio.Flow.close input_w

(* await_closed returns once the other side goes away. *)
let test_await_closed () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let input_r, input_w = Eio_unix.pipe sw in
  let peer =
    Peer.create ~sw ~clock ~name:"test" ~write:ignore
      ~input:(Eio.Buf_read.of_flow ~max_size:65536 input_r)
  in
  Peer.start peer;
  let closed = Eio.Fiber.fork_promise ~sw (fun () -> Peer.await_closed peer) in
  Eio.Fiber.yield ();
  Alcotest.(check bool) "still open" false (Eio.Promise.is_resolved closed);
  Eio.Flow.close input_w;
  (match
     Eio.Time.with_timeout clock 1.0 (fun () -> Ok (Eio.Promise.await_exn closed))
   with
  | Ok () -> ()
  | Error `Timeout -> Alcotest.fail "await_closed did not return");
  (* And at once, now that it is closed. *)
  Peer.await_closed peer

let test_null_id () =
  check_roundtrip
    (Error_response { id = Null; error = Error.parse_error "bad" });
  check_roundtrip (Request { id = Null; method_ = "x"; params = `Null })

(* Standard codes map to their variants and back; others are kept as is. *)
let test_error_codes () =
  List.iter
    (fun (code, n) ->
      Alcotest.(check int) "to int" n (Error.int_of_code code);
      Alcotest.(check bool) "of int" true (Error.code_of_int n = code))
    Error.
      [
        (Parse_error, -32700);
        (Invalid_request, -32600);
        (Method_not_found, -32601);
        (Invalid_params, -32602);
        (Internal_error, -32603);
        (Other (-32002), -32002);
        (Other 42, 42);
      ];
  let error = Error.invalid_params ~data:(`Int 1) "bad" in
  Alcotest.(check string) "wire"
    {|{"code":-32602,"message":"bad","data":1}|}
    (Yojson.Safe.to_string (Error.to_json error));
  Alcotest.(check bool) "round-trip" true
    (Error.of_json (Error.to_json error) = Ok error)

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
          Alcotest.test_case "error codes" `Quick test_error_codes;
          Alcotest.test_case "null id" `Quick test_null_id;
        ] );
      ( "peer",
        [
          Alcotest.test_case "write failure fails pending requests" `Quick
            test_write_failure_fails_pending;
          Alcotest.test_case "invalid input is answered" `Quick
            test_invalid_input;
          Alcotest.test_case "await_closed" `Quick test_await_closed;
        ] );
    ]
