(* The relay's core, without processes or sockets: frames in, frames out. *)

let j = Yojson.Safe.from_string
let s = Yojson.Safe.to_string

(* Frames available now, without waiting for more. *)
let available conn =
  let rec loop acc =
    match
      Eio.Fiber.first
        (fun () -> `Frame (Relay.next_frame conn))
        (fun () ->
          Eio.Fiber.yield ();
          `Empty)
    with
    | `Frame (Some f) -> loop (j f :: acc)
    | `Frame None -> List.rev (`String "closed" :: acc)
    | `Empty -> List.rev acc
  in
  loop []

let seqs frames =
  List.filter_map (fun f -> match Yojson.Safe.Util.member "seq" f with `Int n -> Some n | _ -> None) frames

let notification n =
  s (`Assoc [ ("jsonrpc", `String "2.0"); ("method", `String "session/update"); ("params", `Assoc [ ("n", `Int n) ]) ])

let request ?(params = `Assoc []) id m =
  s (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("method", `String m); ("params", params) ])

let response id = s (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", `Assoc []) ])

let host_frame seq msg = s (`Assoc [ ("seq", `Int seq); ("msg", j msg) ])

let with_relay ?(bridge = None) f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let to_agent = ref [] in
  let served = ref [] in
  (* A long line comes in pieces. *)
  let pieces = Buffer.create 64 in
  let take piece =
    Buffer.add_string pieces piece;
    let text = Buffer.contents pieces in
    match String.rindex_opt text '\n' with
    | None -> ()
    | Some i ->
        Buffer.clear pieces;
        Buffer.add_string pieces (String.sub text (i + 1) (String.length text - i - 1));
        String.split_on_char '\n' (String.sub text 0 i) |> List.iter (fun line -> to_agent := j line :: !to_agent)
  in
  let relay =
    Relay.create ~sw ~clock:(Eio.Stdenv.clock env) ~channel:"c1"
      ~to_agent:take
      ~on_write_failed:(fun reason -> Alcotest.fail ("write to the agent failed: " ^ reason))
      ~serve:(fun m _ ->
        served := m :: !served;
        Ok (`Assoc [ ("content", `String "hi") ]))
      ~bridge ()
  in
  (* Lines reach [to_agent] through the relay's writer fiber: let it run. *)
  let settle () = for _ = 1 to 50 do Eio.Fiber.yield () done in
  f relay
    ~sent_to_agent:(fun () -> settle (); List.rev !to_agent)
    ~served:(fun () -> settle (); List.rev !served)

let attach ?after ?(channel = "c1") relay epoch =
  match Relay.attach relay ~epoch ~after ~channel:(Some channel) with
  | Ok c -> c
  | Error (Relay.Stale_epoch n) -> Alcotest.failf "stale epoch (highest %d)" n

let hello f = Yojson.Safe.Util.(member "hello" f)

let test_initialize () =
  with_relay @@ fun relay ~sent_to_agent ~served:_ ->
  let c = attach relay 1 in
  let init =
    request (`String "1:1") "initialize"
      ~params:(`Assoc [ ("clientCapabilities", `Assoc [ ("fs", `Assoc [ ("readTextFile", `Bool false) ]); ("x", `Int 1) ]) ])
  in
  Relay.from_host relay c (host_frame 1 init);
  match sent_to_agent () with
  | [ msg ] ->
      let caps = Yojson.Safe.Util.(msg |> member "params" |> member "clientCapabilities") in
      Alcotest.(check string) "fs" {|{"readTextFile":true,"writeTextFile":true}|}
        (s (Yojson.Safe.Util.member "fs" caps));
      Alcotest.(check string) "terminal" "true" (s (Yojson.Safe.Util.member "terminal" caps));
      Alcotest.(check string) "the rest kept" "1" (s (Yojson.Safe.Util.member "x" caps))
  | l -> Alcotest.failf "sent to the agent: %d messages" (List.length l)

(* An error answer to initialize, with bridges on (the rewrite applies):
   the host gets it as it is, and the relay goes on (C1). *)
let test_initialize_error () =
  with_relay ~bridge:(Some (fun ~name:_ ~server_id:_ -> `Assoc [])) @@ fun relay ~sent_to_agent ~served:_ ->
  let c = attach relay 1 in
  ignore (available c);
  Relay.from_host relay c (host_frame 1 (request (`String "1:1") "initialize"));
  let id = match sent_to_agent () with [ msg ] -> Yojson.Safe.Util.member "id" msg | _ -> Alcotest.fail "initialize not sent" in
  Relay.from_agent relay
    (s (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("error", `Assoc [ ("code", `Int (-32603)); ("message", `String "no") ]) ]));
  Relay.from_agent relay (notification 1);
  match List.map (Yojson.Safe.Util.member "msg") (available c) with
  | [ err; n ] ->
      Alcotest.(check string) "the error, as it is" {|{"code":-32603,"message":"no"}|} (s (Yojson.Safe.Util.member "error" err));
      Alcotest.(check string) "the relay goes on" "session/update" Yojson.Safe.Util.(member "method" n |> to_string)
  | l -> Alcotest.failf "to the host: %s" (s (`List l))

let test_served_locally () =
  with_relay @@ fun relay ~sent_to_agent ~served ->
  let c = attach relay 1 in
  ignore (available c);
  Relay.from_agent relay (request (`Int 7) "fs/read_text_file" ~params:(`Assoc [ ("path", `String "a") ]));
  Eio.Fiber.yield ();
  Alcotest.(check (list string)) "served" [ "fs/read_text_file" ] (served ());
  Alcotest.(check int) "not sent to the host" 0 (List.length (available c));
  match sent_to_agent () with
  | [ r ] -> Alcotest.(check string) "answered" {|{"content":"hi"}|} (s (Yojson.Safe.Util.member "result" r))
  | _ -> Alcotest.fail "no answer"

let test_replay () =
  with_relay @@ fun relay ~sent_to_agent:_ ~served:_ ->
  List.iter (fun n -> Relay.from_agent relay (notification n)) [ 1; 2; 3 ];
  let c = attach relay 1 ~after:1 in
  let frames = available c in
  Alcotest.(check string) "hello first" {|{"channel":"c1","lastHostSeq":0}|} (s (hello (List.hd frames)));
  Alcotest.(check (list int)) "after 1" [ 2; 3 ] (seqs frames);
  Relay.from_agent relay (notification 4);
  Alcotest.(check (list int)) "live" [ 4 ] (seqs (available c));
  let c2 = attach relay 1 ~after:9 in
  Alcotest.(check (list int)) "beyond the end: everything" [ 1; 2; 3; 4 ] (seqs (available c2));
  (match Relay.attach relay ~epoch:1 ~after:(Some 3) ~channel:None with
  | Ok c -> Alcotest.(check (list int)) "no channel: everything" [ 1; 2; 3; 4 ] (seqs (available c))
  | Error _ -> Alcotest.fail "refused");
  let c3 = attach relay 1 ~after:3 ~channel:"other" in
  Alcotest.(check (list int)) "another channel: everything" [ 1; 2; 3; 4 ] (seqs (available c3));
  Alcotest.(check bool) "replaced connections close" true
    (List.mem (`String "closed") (available c))

let test_pending_requests () =
  with_relay @@ fun relay ~sent_to_agent ~served:_ ->
  let perm = request (`Int 5) "session/request_permission" in
  Relay.from_agent relay perm;
  Relay.from_agent relay (notification 1);
  let c = attach relay 1 in
  Alcotest.(check (list int)) "sent" [ 1; 2 ] (seqs (available c));
  Relay.detach relay c;
  (* A new host process: it has processed everything, but lost the
     request. It comes again, and only it. *)
  let c = attach relay 2 ~after:2 in
  Alcotest.(check (list int)) "the request again" [ 1 ] (seqs (available c));
  Relay.from_host relay c (host_frame 1 (response (`Int 5)));
  Alcotest.(check int) "answered" 0 (Relay.pending_for_host relay);
  Alcotest.(check int) "the answer reached the agent" 1 (List.length (sent_to_agent ()));
  let c = attach relay 2 ~after:2 in
  Alcotest.(check (list int)) "not again once answered" [] (seqs (available c))

(* C4: the agent cannot use an id of agentd's own requests, before or while
   agentd uses it: it is refused, and the answer to agentd's reaches agentd. *)
let test_own_ids () =
  with_relay @@ fun relay ~sent_to_agent ~served ->
  let c = attach relay 1 in
  ignore (available c);
  Relay.from_agent relay (request (`String "agentd/0") "session/request_permission");
  Alcotest.(check (list int)) "not sent to the host" [] (seqs (available c));
  let own = ref (`String "none") in
  let outcome =
    Eio.Fiber.pair
      (fun () -> Relay.request_host relay ~on_id:(fun id -> own := id) ~method_:"mcp/message" (`Assoc []))
      (fun () ->
        Eio.Fiber.yield ();
        Relay.from_agent relay (request !own "session/request_permission");
        Relay.from_agent relay (request !own "fs/read_text_file");
        Alcotest.(check int) "agentd's request only" 1 (List.length (seqs (available c)));
        Relay.from_host relay c (host_frame 1 (response !own)))
    |> fst
  in
  Alcotest.(check bool) "agentd got its answer" true (outcome = Ok (`Assoc []));
  Alcotest.(check (list string)) "nothing served" [] (served ());
  Alcotest.(check (list string)) "each refused" [ {|"agentd/0" -32600|}; s !own ^ " -32600"; s !own ^ " -32600" ]
    (List.map
       (fun m -> Yojson.Safe.Util.(s (member "id" m) ^ " " ^ s (member "error" m |> member "code")))
       (sent_to_agent ()));
  (* Only that prefix: other ids pass. *)
  Relay.from_agent relay (request (`String "agentd") "session/request_permission");
  Alcotest.(check int) "another id" 1 (List.length (seqs (available c)))

(* tc1g4d3s: a connection's frames in strictly ascending seq, each once,
   the replay first. Here: an unanswered request below [after] (2); what
   follows [after] (4, and 5, an unanswered request too, so in both sets);
   then a live frame (6). *)
let test_order () =
  with_relay @@ fun relay ~sent_to_agent:_ ~served:_ ->
  Relay.from_agent relay (notification 1);
  Relay.from_agent relay (request (`Int 7) "session/request_permission");
  Relay.from_agent relay (notification 3);
  Relay.from_agent relay (notification 4);
  Relay.from_agent relay (request (`Int 8) "session/request_permission");
  let c = attach relay 1 ~after:3 in
  Relay.from_agent relay (notification 6);
  let frames = available c in
  Alcotest.(check bool) "the hello first" true (hello (List.hd frames) <> `Null);
  Alcotest.(check (list int)) "below after, after it, live: ascending, each once" [ 2; 4; 5; 6 ] (seqs frames)

let test_epochs () =
  with_relay @@ fun relay ~sent_to_agent ~served:_ ->
  let c = attach relay 3 in
  Relay.from_host relay c (host_frame 1 (notification 1));
  Relay.from_host relay c (host_frame 2 (notification 2));
  Relay.from_host relay c (host_frame 2 (notification 2));
  Alcotest.(check int) "duplicates dropped" 2 (List.length (sent_to_agent ()));
  (match Relay.attach relay ~epoch:2 ~after:None ~channel:None with
  | Error (Relay.Stale_epoch 3) -> ()
  | _ -> Alcotest.fail "a lower epoch attached");
  let c' = attach relay 3 in
  Alcotest.(check string) "same epoch: the host's position" {|{"channel":"c1","lastHostSeq":2}|}
    (s (hello (List.hd (available c'))));
  Relay.from_host relay c (host_frame 3 (notification 3));
  Alcotest.(check int) "the replaced connection is ignored" 2 (List.length (sent_to_agent ()));
  let c'' = attach relay 4 in
  Alcotest.(check string) "new epoch: from 0" {|{"channel":"c1","lastHostSeq":0}|}
    (s (hello (List.hd (available c''))));
  Relay.from_host relay c'' (host_frame 1 (notification 4));
  Alcotest.(check int) "numbered again from 1" 3 (List.length (sent_to_agent ()))

let test_exit () =
  with_relay @@ fun relay ~sent_to_agent:_ ~served:_ ->
  let c = attach relay 1 in
  ignore (available c);
  Relay.from_host relay c (host_frame 1 (request (`String "1:1") "session/prompt"));
  Relay.agent_exited relay (`Assoc [ ("exitCode", `Int 3) ]);
  let frames = available c in
  (match frames with
  | [ err; exit; `String "closed" ] ->
      Alcotest.(check string) "the prompt fails" {|"1:1"|} (s Yojson.Safe.Util.(err |> member "msg" |> member "id"));
      Alcotest.(check string) "then the exit" {|{"status":{"exitCode":3}}|} (s (Yojson.Safe.Util.member "exit" exit))
  | _ -> Alcotest.failf "frames: %s" (s (`List frames)));
  Alcotest.(check bool) "delivered" true (Eio.Promise.is_resolved (Relay.exit_delivered relay));
  let c = attach relay 1 ~after:1 in
  Alcotest.(check int) "a later attach ends with the exit" 2
    (List.length (List.filter (fun f -> f <> `String "closed") (available c)));
  (* A request after the exit is dropped: the channel stays as it was. *)
  let c = attach relay 1 ~after:2 in
  ignore (available c);
  let before = Relay.last_seq relay in
  Relay.from_host relay c (host_frame 2 (request (`String "1:2") "session/prompt"));
  Alcotest.(check int) "nothing logged after the exit" before (Relay.last_seq relay)

let test_ack () =
  with_relay @@ fun relay ~sent_to_agent:_ ~served:_ ->
  Relay.from_agent relay (request (`Int 1) "session/request_permission");
  List.iter (fun n -> Relay.from_agent relay (notification n)) [ 1; 2 ];
  let c = attach relay 1 in
  ignore (available c);
  Relay.from_host relay c {|{"ack": 2}|};
  let c = attach relay 2 ~after:0 in
  Alcotest.(check (list int)) "trimmed, the request kept" [ 1; 3 ] (seqs (available c))

(* eczscha9: the relay acknowledges the host's frames it has taken, in
   batches: at 64 frames, at 256 KiB, or 1 s after the last one. *)
let acks frames = List.filter_map (fun f -> match Yojson.Safe.Util.member "ack" f with `Int n -> Some n | _ -> None) frames

let test_acks_batched () =
  with_relay @@ fun relay ~sent_to_agent ~served:_ ->
  let c = attach relay 1 in
  Alcotest.(check string) "the hello" "0" (s (Yojson.Safe.Util.member "lastHostSeq" (hello (List.hd (available c)))));
  for n = 1 to 63 do Relay.from_host relay c (host_frame n (notification n)) done;
  Alcotest.(check (list int)) "none at 63 frames" [] (acks (available c));
  (* A duplicate is not taken again. *)
  Relay.from_host relay c (host_frame 63 (notification 63));
  Alcotest.(check (list int)) "nor for a duplicate" [] (acks (available c));
  Relay.from_host relay c (host_frame 64 (notification 64));
  Alcotest.(check (list int)) "one at 64" [ 64 ] (acks (available c));
  Alcotest.(check int) "all reached the agent" 64 (List.length (sent_to_agent ()));
  (* Bytes: a frame of 256 KiB alone. *)
  let big = s (`Assoc [ ("jsonrpc", `String "2.0"); ("method", `String "x"); ("params", `String (String.make (256 * 1024) 'x')) ]) in
  Relay.from_host relay c (host_frame 65 (notification 65));
  Relay.from_host relay c (host_frame 66 big);
  Alcotest.(check (list int)) "one at 256 KiB, the counts starting again after an ack" [ 66 ] (acks (available c));
  let padded n kib = s (`Assoc [ ("jsonrpc", `String "2.0"); ("method", `String "x"); ("params", `Assoc [ ("n", `Int n); ("pad", `String (String.make (kib * 1024) 'x')) ]) ]) in
  Relay.from_host relay c (host_frame 67 (padded 67 200));
  Alcotest.(check (list int)) "none under 256 KiB" [] (acks (available c));
  Relay.from_host relay c (host_frame 68 (padded 68 60));
  Alcotest.(check (list int)) "one past it, over two frames" [ 68 ] (acks (available c))

let test_acks_delay () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  let relay =
    Relay.create ~sw ~clock ~channel:"c1" ~to_agent:ignore
      ~on_write_failed:(fun reason -> Alcotest.fail reason)
      ~serve:(fun _ _ -> Ok `Null)
      ~bridge:None ()
  in
  let c = attach relay 1 in
  ignore (available c);
  Relay.from_host relay c (host_frame 1 (notification 1));
  Eio.Time.sleep clock 0.6;
  Relay.from_host relay c (host_frame 2 (notification 2));
  Eio.Time.sleep clock 0.6;
  Alcotest.(check (list int)) "1.2 s after the first, 0.6 s after the last: none yet" [] (acks (available c));
  Eio.Time.sleep clock 0.6;
  Alcotest.(check (list int)) "1 s after the last" [ 2 ] (acks (available c));
  Eio.Time.sleep clock 1.2;
  Alcotest.(check (list int)) "once" [] (acks (available c));
  (* A connection replaced before its ack is due: the new one has the
     frame in its hello, and no ack of the old one's. *)
  Relay.from_host relay c (host_frame 3 (notification 3));
  let c2 = attach relay 1 ~after:3 in
  Alcotest.(check string) "the hello has it" "3" (s (Yojson.Safe.Util.member "lastHostSeq" (hello (List.hd (available c2)))));
  Eio.Time.sleep clock 1.2;
  Alcotest.(check (list int)) "no ack on the new connection" [] (acks (available c2));
  (* A new epoch numbers from 1 again, and so do its acks. *)
  let c3 = attach relay 2 in
  ignore (available c3);
  Relay.from_host relay c3 (host_frame 1 (notification 1));
  Eio.Time.sleep clock 1.2;
  Alcotest.(check (list int)) "the new epoch's numbering" [ 1 ] (acks (available c3))

let test_no_ack_after_exit () =
  with_relay @@ fun relay ~sent_to_agent:_ ~served:_ ->
  let c = attach relay 1 in
  ignore (available c);
  for n = 1 to 63 do Relay.from_host relay c (host_frame n (notification n)) done;
  Relay.agent_exited relay (`Assoc [ ("exitCode", `Int 0) ]);
  Relay.from_host relay c (host_frame 64 (request (`String "1:9") "session/prompt"));
  match List.rev (available c) with
  | `String "closed" :: last :: _ -> Alcotest.(check string) "the exit frame is the last" {|{"exit":{"status":{"exitCode":0}}}|} (s last)
  | l -> Alcotest.failf "frames: %s" (s (`List l))

(* C9: an agent that takes nothing from its input. The write fails after
   [write_timeout] and the caller is told, once; later lines are dropped;
   the relay's switch ends at once although a write is in progress. Before,
   the write held a protected lock and the switch could not end. *)
let test_stuck_agent () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let failures = ref [] in
  let t0 = Eio.Time.now clock in
  Eio.Switch.run (fun sw ->
      let relay =
        Relay.create ~write_timeout:0.2 ~sw ~clock ~channel:"c1"
          ~to_agent:(fun _ -> Eio.Fiber.await_cancel ())
          ~on_write_failed:(fun reason -> failures := reason :: !failures)
          ~serve:(fun _ _ -> Ok `Null)
          ~bridge:None ()
      in
      let c = attach relay 1 in
      Relay.from_host relay c (host_frame 1 (request (`String "1:1") "initialize"));
      let rec wait n =
        if !failures = [] && n > 0 then (
          Eio.Time.sleep clock 0.05;
          wait (n - 1))
      in
      wait 40;
      Alcotest.(check int) "told once" 1 (List.length !failures);
      Relay.from_host relay c (host_frame 2 (notification 1));
      Eio.Time.sleep clock 0.3;
      Alcotest.(check int) "still once" 1 (List.length !failures));
  Alcotest.(check bool) "within a second or so" true (Eio.Time.now clock -. t0 < 2.0);
  (* With no deadline in sight, the switch still ends at once. *)
  let t1 = Eio.Time.now clock in
  Eio.Switch.run (fun sw ->
      let relay =
        Relay.create ~sw ~clock ~channel:"c1"
          ~to_agent:(fun _ -> Eio.Fiber.await_cancel ())
          ~on_write_failed:(fun _ -> Alcotest.fail "no failure expected")
          ~serve:(fun _ _ -> Ok `Null)
          ~bridge:None ()
      in
      let c = attach relay 1 in
      Relay.from_host relay c (host_frame 1 (request (`String "1:1") "initialize"));
      Eio.Fiber.yield ());
  Alcotest.(check bool) "the switch ends at once" true (Eio.Time.now clock -. t1 < 1.0)

(* wsc4z3wx: the unanswered prompts, with the channel and the last seq. *)
let check_snapshot relay what prompts last_seq =
  let snap = Relay.snapshot relay in
  Alcotest.(check (list string)) (what ^ ": prompts") (List.sort compare (List.map s prompts))
    (List.sort compare (List.map s snap.prompts));
  Alcotest.(check int) (what ^ ": last seq") last_seq snap.last_seq;
  Alcotest.(check string) (what ^ ": channel") "c1" snap.channel;
  Alcotest.(check bool) (what ^ ": a turn") (prompts <> []) (Relay.turn_in_progress relay)

let test_snapshot () =
  with_relay @@ fun relay ~sent_to_agent:_ ~served:_ ->
  let check = check_snapshot relay in
  check "at first" [] 0;
  let c = attach relay 1 in
  Relay.from_host relay c (host_frame 1 (request (`String "1:1") "session/new"));
  check "another request" [] 0;
  Relay.from_host relay c (host_frame 2 (request (`String "1:2") "session/prompt"));
  Relay.from_host relay c (host_frame 3 (request (`Int 7) "session/prompt"));
  check "two prompts, ids as sent" [ `String "1:2"; `Int 7 ] 0;
  Relay.from_agent relay (notification 1);
  Relay.from_agent relay (response (`Int 7));
  check "one answered, its answer numbered" [ `String "1:2" ] 2;
  Relay.detach relay c;
  check "detached" [ `String "1:2" ] 2;
  let c2 = attach relay 2 in
  check "a higher epoch" [ `String "1:2" ] 2;
  Relay.from_host relay c (host_frame 4 (request (`String "1:4") "session/prompt"));
  check "a prompt on a replaced connection" [ `String "1:2" ] 2;
  Relay.from_host relay c2 (host_frame 1 (request (`String "2:1") "session/prompt"));
  Relay.agent_exited relay (`Assoc [ ("code", `Int 1) ]);
  (* Both prompts' errors and the session/new's. *)
  check "the agent gone, the errors numbered" [] 5;
  Alcotest.(check (list int)) "they are the host's to read" [ 1; 2; 3; 4; 5 ] 
    (seqs (List.filter (fun f -> f <> `String "closed") (available c2)))

(* An agent that takes nothing until [go], its queue full (one line being
   written, 16 queued), and a prompt waiting for room on a connection served
   as agentd does: when another attaches, the one that waits is cancelled.
   [f] then attaches. *)
let with_full_queue f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let go, resolve = Eio.Promise.create () in
  let written = ref [] in
  let relay =
    Relay.create ~sw ~clock:(Eio.Stdenv.clock env) ~channel:"c1"
      ~to_agent:(fun line ->
        Eio.Promise.await go;
        written := j line :: !written)
      ~on_write_failed:(fun reason -> Alcotest.fail reason)
      ~serve:(fun _ _ -> Ok `Null)
      ~bridge:None ()
  in
  let settle () = for _ = 1 to 100 do Eio.Fiber.yield () done in
  let ids () =
    List.rev_map (fun m -> match Yojson.Safe.Util.member "id" m with `String i -> i | other -> s other) !written
  in
  let prompt = request (`String "1:18") "session/prompt" in
  let c = attach relay 1 in
  let ended = ref false in
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Fiber.first
        (fun () ->
          let rec loop () = match Relay.next_frame c with Some _ -> loop () | None -> () in
          loop ())
        (fun () ->
          for i = 1 to 17 do
            Relay.from_host relay c (host_frame i (request (`String (Printf.sprintf "1:%d" i)) "x/y"));
            Eio.Fiber.yield ()
          done;
          Relay.from_host relay c (host_frame 18 prompt);
          Alcotest.fail "the prompt did not wait for room");
      ended := true);
  settle ();
  (* It waits: not received, so not a turn. *)
  check_snapshot relay "waiting for room" [] 0;
  f relay ~prompt
    ~attach:(fun epoch ->
      let c = attach relay epoch in
      settle ();
      Alcotest.(check bool) "the old connection ended" true !ended;
      c)
    ~drain:(fun () ->
      ignore (Eio.Promise.try_resolve resolve ());
      settle ();
      ids ())

let first_17 = List.init 17 (fun i -> Printf.sprintf "1:%d" (i + 1))

let last_host_seq c =
  match available c with
  | f :: _ -> Yojson.Safe.Util.(hello f |> member "lastHostSeq" |> to_int)
  | [] -> Alcotest.fail "no hello"

(* Before, the prompt was counted and recorded, then lost with its
   connection: a turn in progress until the agent's exit. *)
let test_full_queue_new_epoch () =
  with_full_queue @@ fun relay ~prompt:_ ~attach ~drain ->
  let _c2 = attach 2 in
  check_snapshot relay "a new epoch" [] 0;
  Alcotest.(check (list string)) "the prompt never reaches the agent" first_17 (drain ());
  check_snapshot relay "the queue empty" [] 0

let test_full_queue_same_epoch () =
  with_full_queue @@ fun relay ~prompt ~attach ~drain ->
  let c2 = attach 1 in
  Alcotest.(check int) "the prompt is not in the hello's count" 17 (last_host_seq c2);
  Alcotest.(check (list string)) "the first 17 written" first_17 (drain ());
  Relay.from_host relay c2 (host_frame 18 prompt);
  check_snapshot relay "sent again" [ `String "1:18" ] 0;
  Alcotest.(check (list string)) "written, once" (first_17 @ [ "1:18" ]) (drain ());
  Relay.from_agent relay (response (`String "1:18"));
  check_snapshot relay "answered" [] 1

(* A frame received just before its connection ends is not lost. *)
let test_queued_then_replaced () =
  with_relay @@ fun relay ~sent_to_agent ~served:_ ->
  let c = attach relay 1 in
  Relay.from_host relay c (host_frame 1 (request (`String "1:1") "session/prompt"));
  let _c2 = attach relay 2 in
  check_snapshot relay "received" [ `String "1:1" ] 0;
  Alcotest.(check int) "and written" 1 (List.length (sent_to_agent ()))

(* The relay's switch ends at once with the queue full and senders waiting
   for room: a host's, and an answer to the agent. *)
let test_full_queue_stop () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let t0 = Eio.Time.now clock in
  (try
     Eio.Switch.run (fun sw ->
         let relay =
           Relay.create ~sw ~clock ~channel:"c1"
             ~to_agent:(fun _ -> Eio.Fiber.await_cancel ())
             ~on_write_failed:(fun _ -> Alcotest.fail "no failure expected")
             ~serve:(fun _ _ -> Ok `Null)
             ~bridge:None ()
         in
         let c = attach relay 1 in
         Eio.Fiber.fork ~sw (fun () ->
             for i = 1 to 30 do
               Relay.from_host relay c (host_frame i (notification i));
               Eio.Fiber.yield ()
             done;
             Alcotest.fail "the queue was never full");
         for _ = 1 to 50 do Eio.Fiber.yield () done;
         Relay.from_agent relay (request (`Int 1) "fs/read_text_file");
         for _ = 1 to 50 do Eio.Fiber.yield () done;
         Eio.Switch.fail sw Exit)
   with Exit -> ());
  Alcotest.(check bool) "at once" true (Eio.Time.now clock -. t0 < 1.0)

let () =
  Alcotest.run "relay"
    [
      ( "relay",
        [
          Alcotest.test_case "initialize declares fs and terminal" `Quick test_initialize;
          Alcotest.test_case "an error answer to initialize" `Quick test_initialize_error;
          Alcotest.test_case "fs and terminal served locally" `Quick test_served_locally;
          Alcotest.test_case "replay" `Quick test_replay;
          Alcotest.test_case "pending requests" `Quick test_pending_requests;
          Alcotest.test_case "agentd's own ids" `Quick test_own_ids;
          Alcotest.test_case "frames in order, each once" `Quick test_order;
          Alcotest.test_case "epochs" `Quick test_epochs;
          Alcotest.test_case "agent exit" `Quick test_exit;
          Alcotest.test_case "ack" `Quick test_ack;
          Alcotest.test_case "acks, batched" `Quick test_acks_batched;
          Alcotest.test_case "acks, after a delay" `Slow test_acks_delay;
          Alcotest.test_case "no ack after the exit frame" `Quick test_no_ack_after_exit;
          Alcotest.test_case "an agent that does not read" `Quick test_stuck_agent;
          Alcotest.test_case "the unanswered prompts" `Quick test_snapshot;
          Alcotest.test_case "a full queue, a new epoch" `Quick test_full_queue_new_epoch;
          Alcotest.test_case "a full queue, the same epoch" `Quick test_full_queue_same_epoch;
          Alcotest.test_case "received, then replaced" `Quick test_queued_then_replaced;
          Alcotest.test_case "a full queue, the end" `Quick test_full_queue_stop;
        ] );
    ]
