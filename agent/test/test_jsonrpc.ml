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
    Peer.create ~sw ~clock ~name:"test" () ~write
      ~input:(Eio.Buf_read.of_flow ~max_size:65536 input_r)
  in
  Peer.start peer;
  let pending =
    Eio.Fiber.fork_promise ~sw (fun () -> Peer.request peer "slow" `Null)
  in
  (* Accepted: the write fails later, in the writer. *)
  Alcotest.(check bool) "notify accepted" true
    (Result.is_ok (Peer.notify peer "note" `Null));
  Alcotest.(check bool) "flush reports the failure" true
    (Peer.flush ~timeout:1.0 peer = Error Peer.Write_failed);
  (match
     Eio.Time.with_timeout clock 1.0 (fun () ->
         Ok (Eio.Promise.await_exn pending))
   with
  | Error `Timeout -> Alcotest.fail "pending request never completed"
  | Ok (Ok _) -> Alcotest.fail "pending request succeeded"
  | Ok (Error Peer.Write_failed) -> ()
  | Ok (Error failure) ->
      Alcotest.fail ("unexpected failure: " ^ Peer.string_of_failure failure));
  Alcotest.(check bool) "closed" true (Peer.is_closed peer);
  Alcotest.(check bool) "later notify fails" true
    (Peer.notify peer "note" `Null = Error Peer.Write_failed);
  Eio.Flow.close input_w

(* C11: a line that overflows the stack in the parser closes the peer: the
   request waiting fails, and the switch, the caller's, does not. *)
let test_unparsable_depth () =
  Eio_main.run @@ fun env ->
  let gc = Gc.get () in
  Fun.protect ~finally:(fun () -> Gc.set gc) @@ fun () ->
  (* A small stack, so that a small line is too deep. *)
  Gc.set { gc with stack_limit = 64 * 1024 };
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let input_r, input_w = Eio_unix.pipe sw in
  let peer =
    Peer.create ~sw ~clock ~name:"test" () ~write:ignore ~input:(Eio.Buf_read.of_flow ~max_size:(1 lsl 22) input_r)
  in
  Peer.start peer;
  Alcotest.check_raises "started once (C12)" (Invalid_argument "Jsonrpc.Peer.start: already started") (fun () ->
      Peer.start peer);
  let pending = Eio.Fiber.fork_promise ~sw (fun () -> Peer.request peer "slow" `Null) in
  (* The peer may stop reading before the end: not this test's concern. *)
  Eio.Fiber.fork ~sw (fun () -> try Eio.Flow.copy_string (String.make 1_000_000 '[' ^ "\n") input_w with Eio.Io _ -> ());
  (match Eio.Time.with_timeout clock 5.0 (fun () -> Ok (Eio.Promise.await_exn pending)) with
  | Ok (Error Peer.Closed) -> ()
  | Ok (Ok _) -> Alcotest.fail "the request succeeded"
  | Ok (Error f) -> Alcotest.fail ("unexpected failure: " ^ Peer.string_of_failure f)
  | Error `Timeout -> Alcotest.fail "the request still waits");
  Alcotest.(check bool) "closed" true (Peer.is_closed peer)

(* A peer whose [write] blocks until [release] is resolved, recording the
   lines it was given (whole: these are short). *)
let blocked_peer ~sw ~clock ?write_timeout () =
  let input_r, input_w = Eio_unix.pipe sw in
  let release, set_release = Eio.Promise.create () in
  let written = ref [] in
  let write line =
    Eio.Promise.await release;
    written := line :: !written
  in
  let peer =
    Peer.create ?write_timeout ~sw ~clock ~name:"test" () ~write
      ~input:(Eio.Buf_read.of_flow ~max_size:65536 input_r)
  in
  Peer.start peer;
  (peer, input_w, set_release, written)

let method_of line =
  match Yojson.Safe.from_string line with
  | `Assoc l -> (match List.assoc_opt "method" l with Some (`String m) -> m | _ -> "?")
  | _ -> "?"

(* C9: a request's timeout counts its time in the queue, and a request
   that gave up before the writer began it is never sent. *)
let test_stuck_writer_timeout () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let peer, input_w, set_release, written = blocked_peer ~sw ~clock () in
  (* The writer is stuck on this one. *)
  let first = Eio.Fiber.fork_promise ~sw (fun () -> Peer.request ~timeout:0.2 peer "first" `Null) in
  Eio.Fiber.yield ();
  let t0 = Eio.Time.now clock in
  (match Peer.request ~timeout:0.2 peer "queued" `Null with
  | Error Peer.Timed_out -> ()
  | Ok _ -> Alcotest.fail "queued request answered"
  | Error f -> Alcotest.fail ("queued request: " ^ Peer.string_of_failure f));
  Alcotest.(check bool) "within its timeout" true (Eio.Time.now clock -. t0 < 1.0);
  (* Cancelled while queued. *)
  (match
     Eio.Fiber.first
       (fun () -> Some (Peer.request peer "cancelled" `Null))
       (fun () -> Eio.Time.sleep clock 0.05; None)
   with
  | None -> ()
  | Some _ -> Alcotest.fail "cancelled request returned");
  ignore (Eio.Promise.await_exn first);
  (* Fill the queue (16, with the two given up on above): a request that
     cannot even be queued still times out. *)
  for _ = 1 to 14 do
    Alcotest.(check bool) "fill accepted" true (Result.is_ok (Peer.notify peer "fill" `Null))
  done;
  let t1 = Eio.Time.now clock in
  (match Peer.request ~timeout:0.2 peer "full" `Null with
  | Error Peer.Timed_out -> ()
  | Ok _ -> Alcotest.fail "request on a full queue answered"
  | Error f -> Alcotest.fail ("request on a full queue: " ^ Peer.string_of_failure f));
  Alcotest.(check bool) "on a full queue, within its timeout" true (Eio.Time.now clock -. t1 < 1.0);
  Eio.Promise.resolve set_release ();
  Alcotest.(check bool) "notify accepted" true (Result.is_ok (Peer.notify peer "after" `Null));
  (match Peer.flush ~timeout:1.0 peer with
  | Ok () -> ()
  | Error f -> Alcotest.fail ("flush: " ^ Peer.string_of_failure f));
  Alcotest.(check (list string)) "sent" ([ "first" ] @ List.init 14 (fun _ -> "fill") @ [ "after" ])
    (List.rev_map method_of !written);
  Eio.Flow.close input_w

(* C9: a write that makes no progress for [write_timeout] breaks the
   connection: waiting requests fail, and so do later sends. *)
let test_stuck_writer_breaks () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let peer, input_w, _set_release, _ = blocked_peer ~sw ~clock ~write_timeout:0.2 () in
  let t0 = Eio.Time.now clock in
  (* A flush waiting on the stuck line learns that it was not written. *)
  let flushed =
    Eio.Fiber.fork_promise ~sw (fun () ->
        Eio.Fiber.yield ();
        Peer.flush peer)
  in
  let stuck = Eio.Fiber.fork_promise ~sw (fun () -> Peer.request ~timeout:5.0 peer "stuck" `Null) in
  Eio.Fiber.yield ();
  (* The queue full behind it, and one more sender waiting for room: it
     learns that its line is lost. *)
  for _ = 1 to 16 do
    Alcotest.(check bool) "fill accepted" true (Result.is_ok (Peer.notify peer "fill" `Null))
  done;
  let blocked = Eio.Fiber.fork_promise ~sw (fun () -> Peer.notify peer "blocked" `Null) in
  (match Eio.Promise.await_exn stuck with
  | Error Peer.Write_failed -> ()
  | Ok _ -> Alcotest.fail "answered"
  | Error f -> Alcotest.fail ("stuck request: " ^ Peer.string_of_failure f));
  Alcotest.(check bool) "after the write timeout" true (Eio.Time.now clock -. t0 < 2.0);
  Alcotest.(check bool) "closed" true (Peer.is_closed peer);
  Alcotest.(check bool) "the blocked sender is told" true
    (Eio.Promise.await_exn blocked = Error Peer.Write_failed);
  Alcotest.(check bool) "the waiting flush reports it" true
    (Eio.Promise.await_exn flushed = Error Peer.Write_failed);
  Alcotest.(check bool) "flush reports it" true (Peer.flush peer = Error Peer.Write_failed);
  Eio.Flow.close input_w

(* metthp3v: settle waits for the requests being handled, then for their answers
   to be written. *)
let test_settle () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let peer, input_w, set_release, written = blocked_peer ~sw ~clock () in
  let handlers = Hashtbl.create 4 in
  Peer.set_request_handler peer (fun _ method_ _ ->
      let p, r = Eio.Promise.create () in
      Hashtbl.replace handlers method_ r;
      Eio.Promise.await p;
      if method_ = "raises" then failwith "broken" else Ok `Null);
  let ask method_ =
    Eio.Flow.copy_string (Printf.sprintf {|{"jsonrpc":"2.0","id":"%s","method":"%s"}|} method_ method_ ^ "\n") input_w;
    while not (Hashtbl.mem handlers method_) do Eio.Time.sleep clock 0.01 done
  in
  let finish method_ = Eio.Promise.resolve (Hashtbl.find handlers method_) () in
  let settling () = Eio.Fiber.fork_promise ~sw (fun () -> Peer.settle peer) in
  let waits what p =
    Eio.Time.sleep clock 0.05;
    Alcotest.(check bool) what false (Eio.Promise.is_resolved p)
  in
  let settled what p =
    match Eio.Time.with_timeout clock 1.0 (fun () -> Ok (Eio.Promise.await_exn p)) with
    | Ok r -> Alcotest.(check bool) what true (r = Ok ())
    | Error `Timeout -> Alcotest.failf "%s: it still waits" what
  in
  settled "nothing to wait for" (settling ());
  ask "one";
  ask "raises";
  Alcotest.(check bool) "flush does not wait for handlers" true (Peer.flush ~timeout:1.0 peer = Ok ());
  Alcotest.(check bool) "it gives up in time" true (Peer.settle ~timeout:0.05 peer = Error Peer.Timed_out);
  let p = settling () in
  finish "one";
  waits "for the other handler" p;
  finish "raises";
  waits "for the answers to be written" p;
  Eio.Promise.resolve set_release ();
  settled "both answered" p;
  Alcotest.(check int) "two answers" 2 (List.length !written);
  (* Closed while it waits: the answer cannot be sent any more. *)
  ask "never";
  let p = settling () in
  waits "for its handler" p;
  Peer.close peer;
  settled "the peer closed" p;
  settled "closed already" (settling ());
  finish "never";
  Eio.Flow.close input_w

(* An answer that waits for room in the queue is waited for. *)
let test_settle_full_queue () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let peer, input_w, set_release, _ = blocked_peer ~sw ~clock () in
  Peer.set_request_handler peer (fun _ _ _ -> Ok `Null);
  ignore (Peer.notify peer "stuck" `Null);
  Eio.Fiber.yield ();
  for _ = 1 to 16 do ignore (Peer.notify peer "fill" `Null) done;
  Eio.Flow.copy_string ({|{"jsonrpc":"2.0","id":1,"method":"m"}|} ^ "\n") input_w;
  Eio.Time.sleep clock 0.05;
  let p = Eio.Fiber.fork_promise ~sw (fun () -> Peer.settle ~timeout:1.0 peer) in
  Eio.Promise.resolve set_release ();
  Alcotest.(check bool) "settled" true (Eio.Promise.await_exn p = Ok ());
  Eio.Flow.close input_w

(* C9: the deadline is on progress. A reader that takes a long line in
   small bites, for longer than [write_timeout] in all, gets all of it. *)
let test_slow_reader () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let input_r, input_w = Eio_unix.pipe sw in
  let out_r, out_w = Eio_unix.pipe sw in
  let peer =
    Peer.create ~write_timeout:0.3 ~sw ~clock ~name:"test" ()
      ~write:(fun piece -> Eio.Flow.copy_string piece out_w)
      ~input:(Eio.Buf_read.of_flow ~max_size:65536 input_r)
  in
  Peer.start peer;
  let big = String.make (1024 * 1024) 'x' in
  let received = Buffer.create (1024 * 1024) in
  let reader =
    Eio.Fiber.fork_promise ~sw (fun () ->
        let buf = Cstruct.create 32768 in
        let rec loop () =
          Eio.Time.sleep clock 0.02;
          let n = Eio.Flow.single_read out_r buf in
          Buffer.add_string received (Cstruct.to_string ~len:n buf);
          if not (String.ends_with ~suffix:"\n" (Buffer.contents received)) then loop ()
        in
        loop ())
  in
  let t0 = Eio.Time.now clock in
  Alcotest.(check bool) "accepted" true (Result.is_ok (Peer.notify peer "big" (`String big)));
  (match Peer.flush ~timeout:30.0 peer with
  | Ok () -> ()
  | Error f -> Alcotest.fail ("flush: " ^ Peer.string_of_failure f));
  (match Eio.Time.with_timeout clock 5.0 (fun () -> Ok (Eio.Promise.await_exn reader)) with
  | Ok () -> ()
  | Error `Timeout -> Alcotest.fail "the reader never got the whole line");
  Alcotest.(check bool) "took longer than the write timeout" true (Eio.Time.now clock -. t0 > 0.3);
  Alcotest.(check bool) "not closed" false (Peer.is_closed peer);
  Alcotest.(check string) "whole" "big" (method_of (String.trim (Buffer.contents received)));
  Eio.Flow.close input_w

(* 900w69ht: what a peer sends (here the adapter or the agent) reaches the
   log bounded and escaped at each site: the log is captured with a plain
   Logs_fmt reporter, which escapes nothing, so this sees the sites' own
   escaping, not agentd's escaping reporter's. The error answers too. *)
let test_hostile_text_logged () =
  let b = Buffer.create 4096 in
  let dst = Format.formatter_of_buffer b in
  let old = Logs.reporter () and old_level = Logs.level () in
  Logs.set_reporter (Logs_fmt.reporter ~dst ());
  Logs.set_level (Some Logs.Debug);
  Fun.protect ~finally:(fun () -> Logs.set_reporter old; Logs.set_level old_level) @@ fun () ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let input_r, input_w = Eio_unix.pipe sw in
  let written = Eio.Stream.create max_int in
  let peer =
    Peer.create ~sw ~clock ~name:"test" ()
      ~write:(fun line -> Eio.Stream.add written line)
      ~input:(Eio.Buf_read.of_flow ~max_size:(1024 * 1024) input_r)
  in
  Peer.set_request_handler peer (fun _ m _ -> if m = "ok" then Ok `Null else failwith ("boom\027[2J" ^ m));
  Peer.set_notification_handler peer (fun _ m _ -> failwith ("boom\027[2J" ^ m));
  Peer.start peer;
  let send line = Eio.Flow.copy_string (line ^ "\n") input_w in
  let hostile = "\027[31m\027]0;TITLE\007\xc2\x9b\xe2\x80\xae" ^ String.make 5000 'x' in
  let method_ = Yojson.Safe.to_string (`String hostile) in
  send (Printf.sprintf {|{"jsonrpc":"2.0","method":%s}|} method_);
  send (Printf.sprintf {|{"jsonrpc":"2.0","id":1,"method":%s}|} method_);
  send "{\"a\": \027[31m\027]0;T\007 nope";
  send (Printf.sprintf {|{"jsonrpc":"2.0","id":%s,"result":1}|} method_);
  send {|{"jsonrpc":"2.0","id":2,"method":"ok"}|};
  (* The answer to the last request: everything before it was handled. *)
  let answers = ref [] in
  let rec until_ok () =
    match Eio.Time.with_timeout clock 2.0 (fun () -> Ok (Eio.Stream.take written)) with
    | Ok line ->
        answers := line :: !answers;
        if not (String.length line > 10 && Yojson.Safe.from_string line |> Yojson.Safe.Util.member "id" = `Int 2) then
          until_ok ()
    | Error `Timeout -> Alcotest.fail "no answer to the last request"
  in
  until_ok ();
  Eio.Time.sleep clock 0.05;
  Format.pp_print_flush dst ();
  let log = Buffer.contents b in
  let lines = String.split_on_char '\n' log |> List.filter (( <> ) "") in
  Alcotest.(check bool) "something was logged" true (List.length lines >= 3);
  List.iter
    (fun l ->
      if String.exists (fun c -> Char.code c < 0x20 || Char.code c = 0x7f || Char.code c = 0x9b) l then
        Alcotest.failf "a control byte in the log line: %S" (String.sub l 0 (min 200 (String.length l)));
      if String.length l > 2000 then Alcotest.failf "an unbounded log line (%d bytes)" (String.length l))
    lines;
  (* The error answers carry the method or Yojson's text: bounded too.
     (JSON-encoded, so control characters are escaped there anyway.) *)
  List.iter
    (fun a -> if String.length a > 2000 then Alcotest.failf "an unbounded error answer (%d bytes)" (String.length a))
    !answers;
  (* "method not found" (a peer with no handler for it) echoes the name:
     bounded and escaped. *)
  let e = Jsonrpc.Error.method_not_found hostile in
  Alcotest.(check bool) "method not found: bounded" true (String.length e.message < 300);
  Alcotest.(check bool) "method not found: escaped" false (String.exists (fun c -> Char.code c < 0x20) e.message);
  Eio.Flow.close input_w

(* Line_writer (yayq552c): lines from several fibers, whole, cancellably,
   with a deadline per piece; a line that did not complete breaks it. *)
let with_line_writer ?(timeout = 0.3) f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let r, w = Eio_unix.pipe sw in
  let writer = Jsonrpc.Line_writer.create ~clock ~timeout (fun text -> Eio.Flow.copy_string text w) in
  f ~sw ~clock ~r ~w writer

(* Reads [n] bytes, [chunk] at a time, [pause] seconds apart. *)
let read_bytes ~clock ~r ?(chunk = 32768) ?(pause = 0.0) n =
  let buf = Cstruct.create chunk and got = Buffer.create n in
  while Buffer.length got < n do
    if pause > 0.0 then Eio.Time.sleep clock pause;
    let k = Eio.Flow.single_read r (Cstruct.sub buf 0 (min chunk (n - Buffer.length got))) in
    Buffer.add_string got (Cstruct.to_string ~len:k buf)
  done;
  Buffer.contents got

let big_line c = String.make (1024 * 1024) c ^ "\n"

let test_line_writer_stall () =
  with_line_writer @@ fun ~sw:_ ~clock ~r:_ ~w:_ writer ->
  let t0 = Eio.Time.now clock in
  (match Jsonrpc.Line_writer.write writer (big_line 'x') with
  | () -> Alcotest.fail "written to a reader that takes nothing"
  | exception Jsonrpc.Stalled -> ());
  Alcotest.(check bool) "within 3 s" true (Eio.Time.now clock -. t0 < 3.0);
  Alcotest.(check bool) "broken" true (Jsonrpc.Line_writer.is_broken writer);
  match Jsonrpc.Line_writer.write writer "x\n" with
  | () -> Alcotest.fail "a line after a broken one"
  | exception Jsonrpc.Line_writer.Broken -> ()

let test_line_writer_cancel () =
  with_line_writer ~timeout:30.0 @@ fun ~sw ~clock ~r ~w:_ writer ->
  (* A writes a long line the reader takes only part of; B waits for the
     lock meanwhile, and is cancelled there: that breaks nothing. *)
  let a = Eio.Fiber.fork_promise ~sw (fun () ->
      Eio.Time.with_timeout clock 0.5 (fun () -> Ok (Jsonrpc.Line_writer.write writer (big_line 'a')))) in
  Eio.Time.sleep clock 0.05;
  (match Eio.Time.with_timeout clock 0.1 (fun () -> Ok (Jsonrpc.Line_writer.write writer "b\n")) with
  | Error `Timeout -> ()
  | Ok () -> Alcotest.fail "B wrote while A held the lock");
  Alcotest.(check bool) "a waiter cancelled: not broken" false (Jsonrpc.Line_writer.is_broken writer);
  ignore (read_bytes ~clock ~r 100_000);
  (match Eio.Promise.await_exn a with
  | Error `Timeout -> ()
  | Ok () -> Alcotest.fail "A's line was written whole");
  Alcotest.(check bool) "a line cut off: broken" true (Jsonrpc.Line_writer.is_broken writer);
  match Jsonrpc.Line_writer.write writer "c\n" with
  | () -> Alcotest.fail "a line after a cut-off one"
  | exception Jsonrpc.Line_writer.Broken -> ()

let test_line_writer_steady () =
  with_line_writer @@ fun ~sw ~clock ~r ~w:_ writer ->
  let total = 2 * String.length (big_line 'a') in
  let reader = Eio.Fiber.fork_promise ~sw (fun () -> read_bytes ~clock ~r ~pause:0.02 total) in
  let t0 = Eio.Time.now clock in
  Eio.Fiber.both
    (fun () -> Jsonrpc.Line_writer.write writer (big_line 'a'))
    (fun () -> Jsonrpc.Line_writer.write writer (big_line 'b'));
  let text = Eio.Promise.await_exn reader in
  Alcotest.(check bool) "slower than the deadline, not cut off" true (Eio.Time.now clock -. t0 > 0.3);
  let lines = String.split_on_char '\n' text |> List.filter (( <> ) "") in
  Alcotest.(check int) "two lines" 2 (List.length lines);
  Alcotest.(check bool) "each whole" true
    (List.for_all (fun l -> String.length l = 1024 * 1024 && String.for_all (( = ) l.[0]) l) lines)

(* C9: [flush] before the end of the switch: the last lines are written,
   though the writer is a daemon. Senders cancelled on the way leave no
   half line. *)
let test_flush_and_whole_lines () =
  let received = Buffer.create 65536 in
  Eio_main.run (fun env ->
      Eio.Switch.run @@ fun sw ->
      let clock = Eio.Stdenv.clock env in
      let input_r, input_w = Eio_unix.pipe sw in
      let peer =
        Peer.create ~sw ~clock ~name:"test" ()
          ~write:(fun piece ->
            Eio.Fiber.yield ();
            Buffer.add_string received piece)
          ~input:(Eio.Buf_read.of_flow ~max_size:65536 input_r)
      in
      Peer.start peer;
      let payload = `String (String.make 10_000 'y') in
      Eio.Fiber.all
        (List.init 20 (fun i () ->
             if i mod 2 = 0 then ignore (Peer.notify peer "kept" payload)
             else
               Eio.Fiber.first
                 (fun () -> ignore (Peer.notify peer "maybe" payload))
                 (fun () -> Eio.Fiber.yield ())));
      ignore (Peer.notify peer "last" `Null);
      (match Peer.flush ~timeout:5.0 peer with
      | Ok () -> ()
      | Error f -> Alcotest.fail ("flush: " ^ Peer.string_of_failure f));
      Eio.Flow.close input_w);
  let lines = String.split_on_char '\n' (Buffer.contents received) |> List.filter (( <> ) "") in
  let methods = List.map method_of lines in
  Alcotest.(check bool) "every line whole" false (List.mem "?" methods);
  Alcotest.(check int) "kept" 10 (List.length (List.filter (( = ) "kept") methods));
  Alcotest.(check string) "the last one last" "last" (List.nth methods (List.length methods - 1))

(* What the peer answers to raw input lines. The test plays the other side:
   it writes lines to the peer and reads back what the peer writes. *)
let test_invalid_input () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let input_r, input_w = Eio_unix.pipe sw in
  let written = Eio.Stream.create max_int in
  let peer =
    Peer.create ~sw ~clock ~name:"test" ()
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
    Peer.create ~sw ~clock ~name:"test" () ~write:ignore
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
          Alcotest.test_case "a line nested too deeply closes the peer" `Quick test_unparsable_depth;
          Alcotest.test_case "await_closed" `Quick test_await_closed;
          Alcotest.test_case "a stuck writer: timeouts, queued requests not sent" `Quick
            test_stuck_writer_timeout;
          Alcotest.test_case "a stuck writer breaks the connection" `Quick
            test_stuck_writer_breaks;
          Alcotest.test_case "settle" `Quick test_settle;
          Alcotest.test_case "settle, with a full queue" `Quick test_settle_full_queue;
          Alcotest.test_case "a slow reader is not timed out" `Quick test_slow_reader;
          Alcotest.test_case "flush, and whole lines" `Quick test_flush_and_whole_lines;
          Alcotest.test_case "hostile text, logged bounded and escaped" `Quick test_hostile_text_logged;
          Alcotest.test_case "Line_writer: a stall breaks it" `Quick test_line_writer_stall;
          Alcotest.test_case "Line_writer: a line cut off breaks it, a cancelled waiter does not" `Quick test_line_writer_cancel;
          Alcotest.test_case "Line_writer: a steady reader, two writers, whole lines" `Quick test_line_writer_steady;
        ] );
    ]
