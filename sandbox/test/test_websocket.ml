(* The WebSocket module: hashes and the handshake, then frames through a
   pipe, a client's bytes read by a server, for each rule of RFC 6455 the
   server enforces. Autobahn's suite (sandbox/scripts/autobahn.sh) checks
   the rest against a live server. *)

let hex s = String.concat "" (List.map (Printf.sprintf "%02x") (List.map Char.code (List.of_seq (String.to_seq s))))

let test_vectors () =
  Alcotest.(check string) "sha1 empty" "da39a3ee5e6b4b0d3255bfef95601890afd80709" (hex (Websocket.sha1 ""));
  Alcotest.(check string) "sha1 abc" "a9993e364706816aba3e25717850c26c9cd0d89d" (hex (Websocket.sha1 "abc"));
  Alcotest.(check string) "sha1 two blocks" "84983e441c3bd26ebaae4aa1f95129e5e54670f1"
    (hex (Websocket.sha1 "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"));
  Alcotest.(check string) "sha1 a million a" "34aa973cd4c4daa4f61eeb2bdbad27316534016f"
    (hex (Websocket.sha1 (String.make 1_000_000 'a')));
  List.iter
    (fun (i, o) ->
      Alcotest.(check string) ("base64 " ^ i) o (Websocket.base64 i);
      Alcotest.(check (option int)) ("decoded length " ^ o) (Some (String.length i))
        (if o = "" then Some 0 else Websocket.base64_decoded_length o))
    [ ("", ""); ("f", "Zg=="); ("fo", "Zm8="); ("foo", "Zm9v"); ("foob", "Zm9vYg=="); ("fooba", "Zm9vYmE="); ("foobar", "Zm9vYmFy") ];
  List.iter
    (fun s -> Alcotest.(check (option int)) ("invalid " ^ s) None (Websocket.base64_decoded_length s))
    [ ""; "Zm9"; "Zm9v!A=="; "Zg=a" ];
  (* RFC 6455, section 1.3. *)
  Alcotest.(check string) "accept" "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=" (Websocket.accept_key "dGhlIHNhbXBsZSBub25jZQ==")

let request ?(meth = `GET) ?(version = `HTTP_1_1) headers =
  Http.Request.make ~meth ~version ~headers:(Http.Header.of_list headers) "/"

let good =
  [
    ("upgrade", "websocket");
    ("connection", "keep-alive, Upgrade");
    ("sec-websocket-key", "dGhlIHNhbXBsZSBub25jZQ==");
    ("sec-websocket-version", "13");
  ]

let test_handshake () =
  (match Websocket.handshake (request good) with
  | Ok r ->
      Alcotest.(check bool) "101" true (Http.Response.status r = `Switching_protocols);
      Alcotest.(check (option string)) "accept" (Some "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=")
        (Http.Header.get (Http.Response.headers r) "sec-websocket-accept")
  | Error (_, e) -> Alcotest.fail e);
  let refused name ?meth ?version headers status =
    match Websocket.handshake (request ?meth ?version headers) with
    | Ok _ -> Alcotest.failf "%s: accepted" name
    | Error (s, _) -> Alcotest.(check bool) name true (s = status)
  in
  let without k = List.remove_assoc k good in
  let with_ k v = (k, v) :: without k in
  refused "POST" ~meth:`POST good `Method_not_allowed;
  refused "HTTP/1.0" ~version:`HTTP_1_0 good `Bad_request;
  refused "no Connection: Upgrade" (with_ "connection" "keep-alive") `Bad_request;
  refused "version 8" (with_ "sec-websocket-version" "8") `Upgrade_required;
  refused "no key" (without "sec-websocket-key") `Bad_request;
  refused "short key" (with_ "sec-websocket-key" "Zm9vYmFy") `Bad_request;
  refused "not base64" (with_ "sec-websocket-key" "dGhlIHNhbXBsZSBub25j!Q==") `Bad_request

(* A server reading [bytes] (a client's frames); returns what it received,
   and what it wrote back. *)
let server_reads ?max_message bytes =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let r, w = Eio_unix.pipe sw in
  let back_r, back_w = Eio_unix.pipe sw in
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Flow.copy_string bytes w;
      Eio.Flow.close w);
  let received =
    Eio.Buf_write.with_flow back_w (fun bw ->
        let conn = Websocket.create ?max_message Websocket.Server (Eio.Buf_read.of_flow ~max_size:(1 lsl 26) r) bw in
        let rec loop acc =
          match Websocket.receive conn with
          | Ok (Websocket.Text t) -> loop (("text:" ^ t) :: acc)
          | Ok (Websocket.Binary b) -> loop (("binary:" ^ string_of_int (String.length b)) :: acc)
          | Error (Websocket.Closed_by_peer (c, r)) ->
              List.rev ((Printf.sprintf "peer closed %s %s" (match c with Some c -> string_of_int c | None -> "-") r) :: acc)
          | Error (Websocket.Closed_by_us (c, r)) -> List.rev (Printf.sprintf "we closed %d %s" c r :: acc)
          | Error Websocket.Transport_ended -> List.rev ("ended" :: acc)
        in
        loop [])
  in
  Eio.Flow.close back_w;
  (received, Eio.Buf_read.(of_flow ~max_size:(1 lsl 20) back_r |> take_all))

(* A client frame, masked with zeros unless [mask] says otherwise. *)
let frame ?(fin = true) ?(rsv = 0) ?(mask = Some "\000\000\000\000") ?len opcode payload =
  let b = Buffer.create 16 in
  Buffer.add_char b (Char.chr ((if fin then 0x80 else 0) lor (rsv lsl 4) lor opcode));
  let m = if mask = None then 0 else 0x80 in
  let n = Option.value len ~default:(String.length payload) in
  if n < 126 then Buffer.add_char b (Char.chr (m lor n))
  else if n < 65536 then (
    Buffer.add_char b (Char.chr (m lor 126));
    Buffer.add_uint16_be b n)
  else (
    Buffer.add_char b (Char.chr (m lor 127));
    Buffer.add_int64_be b (Int64.of_int n));
  Option.iter (Buffer.add_string b) mask;
  Buffer.add_string b payload;
  Buffer.contents b

let close_payload code reason =
  let b = Bytes.create 2 in
  Bytes.set_uint16_be b 0 code;
  Bytes.to_string b ^ reason

let check_received name expected (received, _) =
  Alcotest.(check (list string)) name expected received

let test_messages () =
  let big = String.make 70000 'x' in
  let received, back =
    server_reads
      (String.concat ""
         [
           frame 0x1 "hello";
           frame 0x2 big;
           frame ~fin:false 0x1 "one";
           frame 0x9 "ping!";
           frame ~fin:false 0x0 "two";
           frame 0x0 "three";
           frame ~mask:(Some "abcd") 0x1 (String.mapi (fun i c -> Char.chr (Char.code c lxor Char.code "abcd".[i land 3])) "masked");
           frame 0x1 "é😀";
           frame 0x8 (close_payload 1001 "bye");
         ])
  in
  Alcotest.(check (list string)) "messages"
    [ "text:hello"; "binary:70000"; "text:onetwothree"; "text:masked"; "text:é😀"; "peer closed 1001 bye" ]
    received;
  Alcotest.(check string) "a pong with the ping's payload, then the close echoed"
    ("\x8a\x05ping!" ^ "\x88\x02" ^ close_payload 1001 "") back

let test_violations () =
  let we_close code = [ Printf.sprintf "we closed %d" code ] in
  let closes name code bytes =
    let received, back = server_reads ~max_message:1000 bytes in
    match received with
    | [ last ] when String.starts_with ~prefix:(List.hd (we_close code)) last ->
        Alcotest.(check string) (name ^ ": close frame sent") (Printf.sprintf "%04x" code)
          (hex (String.sub back 2 2))
    | _ -> Alcotest.failf "%s: %s" name (String.concat "; " received)
  in
  closes "unmasked" 1002 (frame ~mask:None 0x1 "x");
  closes "reserved bits" 1002 (frame ~rsv:4 0x1 "x");
  closes "unknown opcode" 1002 (frame 0x3 "x");
  closes "unknown control opcode" 1002 (frame 0xB "x");
  closes "long control frame" 1002 (frame 0x9 (String.make 126 'p'));
  closes "fragmented ping" 1002 (frame ~fin:false 0x9 "p");
  closes "continuation alone" 1002 (frame 0x0 "x");
  closes "new message inside one" 1002 (frame ~fin:false 0x1 "a" ^ frame 0x1 "b");
  closes "not minimal (16 bits)" 1002 (frame ~len:5 0x1 "" |> fun f -> String.sub f 0 1 ^ "\xfe\x00\x05\x00\x00\x00\x00hello");
  closes "invalid UTF-8" 1007 (frame 0x1 "\xff\xfe");
  closes "UTF-8 split across fragments, invalid" 1007 (frame ~fin:false 0x1 "\xce" ^ frame 0x0 "x");
  closes "too big" 1009 (frame 0x2 (String.make 1001 'b'));
  closes "too big, fragmented" 1009 (frame ~fin:false 0x2 (String.make 600 'b') ^ frame 0x0 (String.make 600 'b'));
  closes "too big, 64-bit length" 1009 (frame ~len:100000 0x2 "");
  closes "close of one byte" 1002 (frame 0x8 "\x03");
  closes "close code 1005" 1002 (frame 0x8 (close_payload 1005 ""));
  closes "close code 999" 1002 (frame 0x8 (close_payload 999 ""));
  closes "close reason not UTF-8" 1007 (frame 0x8 (close_payload 1000 "\xff"));
  (* Fail fast: refused on the bad fragment, though the message never ends. *)
  closes "invalid UTF-8, then nothing" 1007 (frame ~fin:false 0x1 "ok\xc0\xaf");
  closes "a surrogate" 1007 (frame 0x1 "\xed\xa0\x80");
  closes "above U+10FFFF" 1007 (frame 0x1 "\xf4\x90\x80\x80");
  closes "overlong" 1007 (frame 0x1 "\xe0\x80\xaf");
  closes "truncated at the end" 1007 (frame 0x1 "a\xe2\x82");
  (* UTF-8 split across fragments, valid once whole. *)
  check_received "UTF-8 across fragments" [ "text:é"; "ended" ]
    (server_reads (frame ~fin:false 0x1 "\xc3" ^ frame 0x0 "\xa9"));
  check_received "an empty close" [ "peer closed - " ] (server_reads (frame 0x8 ""));
  check_received "the transport ends" [ "ended" ] (server_reads (frame ~fin:false 0x1 "abc"))

(* The incremental validator agrees with the standard library's, on
   every string of up to 3 bytes and on random longer ones fed in random
   pieces. *)
let test_utf8 () =
  let incremental pieces =
    let v = Websocket.utf8_start () in
    List.for_all (fun p -> String.for_all (fun c -> Websocket.utf8_feed v (Char.code c)) p) pieces
    && Websocket.utf8_complete v
  in
  let check s pieces =
    if incremental pieces <> String.is_valid_utf_8 s then
      Alcotest.failf "disagree on %s" (String.escaped s)
  in
  for a = 0 to 255 do
    let s1 = String.make 1 (Char.chr a) in
    check s1 [ s1 ];
    for b = 0 to 255 do
      let s2 = s1 ^ String.make 1 (Char.chr b) in
      check s2 [ s2 ];
      (* Third bytes: the interesting ones, and a few others. *)
      List.iter
        (fun c -> let s3 = s2 ^ String.make 1 (Char.chr c) in check s3 [ String.sub s3 0 1; String.sub s3 1 2 ])
        [ 0x00; 0x7f; 0x80; 0x8f; 0x90; 0x9f; 0xa0; 0xbf; 0xc0; 0xc2; 0xe0; 0xf0; 0xf4; 0xff ]
    done
  done;
  let rng = Random.State.make [| 42 |] in
  let pieces_of s =
    let rec cut i acc =
      if i >= String.length s then List.rev acc
      else
        let n = 1 + Random.State.int rng 5 in
        let n = min n (String.length s - i) in
        cut (i + n) (String.sub s i n :: acc)
    in
    cut 0 []
  in
  let alphabet = [| "a"; "\xc3\xa9"; "\xe2\x82\xac"; "\xf0\x9f\x98\x80"; "\xed\x9f\xbf"; "\xee\x80\x80"; "\xf4\x8f\xbf\xbf" |] in
  for _ = 1 to 20000 do
    let s =
      String.concat "" (List.init (Random.State.int rng 8) (fun _ -> alphabet.(Random.State.int rng (Array.length alphabet))))
    in
    (* Valid, or with one byte changed. *)
    let s =
      if s <> "" && Random.State.bool rng then (
        let b = Bytes.of_string s in
        Bytes.set b (Random.State.int rng (Bytes.length b)) (Char.chr (Random.State.int rng 256));
        Bytes.to_string b)
      else s
    in
    check s (pieces_of s)
  done

(* A write that fails (the transport gone) breaks the connection: the next
   send raises Closed, without writing (yayq552c). *)
let test_failed_write () =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let r, _w = Eio_unix.pipe sw in
  let bw = Eio.Buf_write.create 4096 in
  let conn = Websocket.create Websocket.Server (Eio.Buf_read.of_flow ~max_size:1024 r) bw in
  Eio.Buf_write.abort bw;
  let attempt () =
    match Websocket.send_text conn "x" with
    | () -> "sent"
    | exception Eio.Mutex.Poisoned _ -> "poisoned"
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception e -> "failed: " ^ Printexc.to_string e
  in
  let first = attempt () in
  let second = attempt () in
  Alcotest.(check bool) "the first send failed" true (first <> "sent");
  Alcotest.(check string) "the second: Closed" "failed: Websocket.Closed" second

(* --- Writes to a peer that goes or stops reading (yayq552c) ---------------- *)

(* A protected write that hangs cannot be cancelled, so a test of it could
   never end: past [seconds], the watchdog says what that means ([why]) and
   exits the process. *)
let watchdog ~sw ~clock seconds what why =
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Time.sleep clock seconds;
      prerr_endline (Printf.sprintf "FAIL: %s: not done after %gs: %s" what seconds why);
      Unix._exit 3)

let big n = String.make n 'x'

(* Server frames as cohttp writes them: a Buf_write drained by its own
   writer fiber ([with_flow]), which dies when the peer goes, cancelling
   whoever waits on a flush. Coalesce's hang (3ezk3hn1): the peer closes
   in the middle of an 8 MiB frame; the send must end, here within 5 s. *)
let test_peer_closes () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  watchdog ~sw ~clock 10.0 "the peer closed during a write" "a write that cannot be cancelled";
  let a, b = Eio_unix.Net.socketpair_stream ~sw () in
  let outcome =
    try
      Eio.Buf_write.with_flow a (fun w ->
          let ws = Websocket.create ~clock ~write_timeout:5.0 Websocket.Server (Eio.Buf_read.of_flow ~max_size:1024 a) w in
          Eio.Fiber.both
            (fun () -> Websocket.send_text ws (big (8 * 1024 * 1024)))
            (fun () ->
              Eio.Time.sleep clock 0.2;
              Eio.Flow.close b));
      "sent"
    with Eio.Cancel.Cancelled _ as e -> raise e | e -> "raised " ^ Printexc.to_string e
  in
  Alcotest.(check bool) ("the send ended, without being sent: " ^ outcome) true (outcome <> "sent")

(* A peer that stays but takes nothing: the send raises Write_stalled
   within the deadline, and the next one Closed at once. *)
let test_peer_stalls () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  watchdog ~sw ~clock 10.0 "a stalled peer" "no deadline, or one that cannot fire";
  let a, b = Eio_unix.Net.socketpair_stream ~sw () in
  (try
     Eio.Buf_write.with_flow a (fun w ->
         let ws = Websocket.create ~clock ~write_timeout:0.5 Websocket.Server (Eio.Buf_read.of_flow ~max_size:1024 a) w in
         let t0 = Eio.Time.now clock in
         (match Websocket.send_text ws (big (8 * 1024 * 1024)) with
         | () -> Alcotest.fail "sent to a peer that reads nothing"
         | exception Websocket.Write_stalled -> ());
         let took = Eio.Time.now clock -. t0 in
         Alcotest.(check bool) (Printf.sprintf "stalled after %.2fs, within 3s" took) true (took < 3.0);
         (match Websocket.send_text ws "x" with
         | () -> Alcotest.fail "a send after a stall"
         | exception Websocket.Closed -> ());
         (* So that the writer fiber ends, and [with_flow] with it. *)
         Eio.Flow.close b)
   with Eio.Io _ -> ())

(* A peer that reads slowly but steadily is not cut off, however long the
   frame takes: the deadline is on progress (idle 1 s; 16 MiB, read 64 KiB
   every 10 ms, so about 2.5 s in all). *)
let test_steady_reader () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  watchdog ~sw ~clock 60.0 "a steady reader" "the send gave up, and the reader waits for the rest";
  let a, b = Eio_unix.Net.socketpair_stream ~sw () in
  let size = 16 * 1024 * 1024 in
  let received = ref 0 in
  Eio.Buf_write.with_flow a (fun w ->
      let ws = Websocket.create ~clock ~write_timeout:1.0 Websocket.Server (Eio.Buf_read.of_flow ~max_size:1024 a) w in
      Eio.Fiber.both
        (fun () -> Websocket.send_text ws (big size))
        (fun () ->
          let buf = Cstruct.create 65536 in
          while !received < size do
            received := !received + Eio.Flow.single_read b buf;
            Eio.Time.sleep clock 0.01
          done));
  Alcotest.(check bool) "all of it read" true (!received >= size)

(* One fiber waits on a long frame's flush while another appends frames
   faster than the slow (but steady) peer reads: what is pending in the
   buffer rises, yet the peer takes something in every period, so neither
   may stall. Progress is measured as bytes written out, which only grow,
   not as pending bytes falling (coalesce-df's review). *)
let test_steady_reader_while_others_append () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  watchdog ~sw ~clock 60.0 "a steady reader, two senders" "a send gave up, and the reader waits for the rest";
  let a, b = Eio_unix.Net.socketpair_stream ~sw () in
  let long = 1024 * 1024 and frames = 10 and each = 400_000 in
  (* Payloads, and a 10-byte header each (lengths of 64 KiB or more). *)
  let total = long + 10 + (frames * (each + 10)) in
  let received = ref 0 in
  Eio.Buf_write.with_flow a (fun w ->
      let ws = Websocket.create ~clock ~write_timeout:0.3 Websocket.Server (Eio.Buf_read.of_flow ~max_size:1024 a) w in
      Eio.Fiber.all
        [
          (fun () -> Websocket.send_text ws (big long));
          (fun () ->
            (* About 4 MB/s, against a reader of about 3 MB/s. *)
            for _ = 1 to frames do
              Eio.Fiber.fork ~sw (fun () -> Websocket.send_text ws (big each));
              Eio.Time.sleep clock 0.1
            done);
          (fun () ->
            let buf = Cstruct.create 65536 in
            while !received < total do
              received := !received + Eio.Flow.single_read b buf;
              Eio.Time.sleep clock 0.02
            done);
        ]);
  Alcotest.(check int) "every byte read" total !received

(* Two fibers send large frames at once, with no lock: each arrives whole
   and unmixed. This rests on Buf_write.string never yielding
   (flush_deadline.ml): if a later Eio changes that, frames interleave and
   this fails. *)
let test_concurrent_frames () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  watchdog ~sw ~clock 60.0 "concurrent frames" "frames mixed, the reader waits for bytes that never come";
  let a, b = Eio_unix.Net.socketpair_stream ~sw () in
  let frames = 20 and size = 300_000 in
  let got = ref [] in
  Eio.Buf_write.with_flow a (fun w ->
      let ws = Websocket.create ~clock Websocket.Server (Eio.Buf_read.of_flow ~max_size:1024 a) w in
      let client = Websocket.create Websocket.Client (Eio.Buf_read.of_flow ~max_size:(1024 * 1024) b) (Eio.Buf_write.create 1024) in
      let sender c () = for i = 1 to frames do Websocket.send_text ws (String.make (size + i) c) done in
      Eio.Fiber.all
        [
          sender 'a';
          sender 'b';
          (fun () ->
            for _ = 1 to 2 * frames do
              match Websocket.receive client with
              | Ok (Websocket.Text t) -> got := t :: !got
              | Ok (Websocket.Binary _) -> Alcotest.fail "a binary frame"
              | Error _ -> Alcotest.fail "the connection ended: frames mixed?"
            done);
        ]);
  let whole t = t <> "" && String.for_all (fun c -> c = t.[0]) t in
  Alcotest.(check int) "every frame" (2 * frames) (List.length !got);
  Alcotest.(check bool) "each one character, so unmixed" true (List.for_all whole !got);
  let lengths c = List.filter_map (fun t -> if t.[0] = c then Some (String.length t) else None) !got |> List.sort compare in
  let expected = List.init frames (fun i -> size + i + 1) in
  Alcotest.(check (list int)) "a's, whole" expected (lengths 'a');
  Alcotest.(check (list int)) "b's, whole" expected (lengths 'b')

let () =
  Alcotest.run "websocket"
    [
      ( "websocket",
        [
          Alcotest.test_case "vectors" `Quick test_vectors;
          Alcotest.test_case "handshake" `Quick test_handshake;
          Alcotest.test_case "messages" `Quick test_messages;
          Alcotest.test_case "violations" `Quick test_violations;
          Alcotest.test_case "UTF-8, incrementally" `Quick test_utf8;
          Alcotest.test_case "a failed write breaks the connection" `Quick test_failed_write;
          Alcotest.test_case "the peer closes during a write" `Quick test_peer_closes;
          Alcotest.test_case "a peer that takes nothing" `Quick test_peer_stalls;
          Alcotest.test_case "a slow, steady reader" `Quick test_steady_reader;
          Alcotest.test_case "a slow, steady reader while others append" `Quick test_steady_reader_while_others_append;
          Alcotest.test_case "frames whole without a lock (Buf_write.string never yields)" `Quick test_concurrent_frames;
        ] );
    ]
