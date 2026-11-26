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
  let relay =
    Relay.create ~sw ~clock:(Eio.Stdenv.clock env) ~channel:"c1"
      ~to_agent:(fun line -> to_agent := j line :: !to_agent)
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
          Alcotest.test_case "frames in order, each once" `Quick test_order;
          Alcotest.test_case "epochs" `Quick test_epochs;
          Alcotest.test_case "agent exit" `Quick test_exit;
          Alcotest.test_case "ack" `Quick test_ack;
          Alcotest.test_case "an agent that does not read" `Quick test_stuck_agent;
        ] );
    ]
