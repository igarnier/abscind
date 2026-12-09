(* The sandboxes' networks and the egress proxy (h8n7pxv7), on the stand-in for
   podman (harness.ml). *)

open Harness

let name_of key = Spec.Name.of_key key
let net key = (name_of key :> string) ^ "-net"
let strings = Alcotest.(slist string compare)

let created t keys =
  List.iter
    (fun key ->
      let a = put t key (`Assoc [ ("agent", `String "mock") ]) in
      if a.status <> 201 then Alcotest.failf "%s: %d %s" key a.status a.body)
    keys

let proxy t = List.find_opt (fun (c : Standin_state.container) -> c.name = Policy.proxy_name t.ctx) (state t).containers

(* The sandboxes' networks that it is on. *)
let attached t =
  match proxy t with
  | None -> []
  | Some p -> List.filter (fun n -> n <> Policy.proxy_out_network t.ctx) p.networks

(* As after a start that could not attach them. *)
let detach t keys =
  let nets = List.map net keys in
  change t (fun s ->
      {
        s with
        containers =
          List.map
            (fun (c : Standin_state.container) ->
              if c.name = Policy.proxy_name t.ctx then { c with networks = List.filter (fun n -> not (List.mem n nets)) c.networks }
              else c)
            s.containers;
      })

let kinds key =
  match Problems.problems_json (name_of key) with `List l -> List.filter_map (Helpers.string_member "kind") l | _ -> []

let rule t which how = change t (fun s -> { s with rules = [ { which = Words which; how; deaf = false } ] })
let well t = change t (fun s -> { s with rules = [] })
let connects t =
  List.filter_map
    (fun (c : Standin_state.command) -> match c.args with [ "network"; "connect"; _; _; n; _ ] -> Some n | _ -> None)
    (commands t)

let test_attached () =
  run @@ fun t ->
  created t [ "t1-a"; "t1-b"; "t1-c" ];
  forget t;
  Proxy.attach_missing t.ctx;
  Alcotest.check strings "nothing to do" [] (connects t);
  detach t [ "t1-b" ];
  Proxy.attach_missing t.ctx;
  Alcotest.check strings "the one that was missing" [ net "t1-b" ] (connects t);
  Alcotest.check strings "all of them" [ net "t1-a"; net "t1-b"; net "t1-c" ] (attached t);
  Alcotest.check strings "no problem" [] (List.concat_map kinds [ "t1-a"; "t1-b"; "t1-c" ])

let test_failing () =
  run @@ fun t ->
  let keys = [ "t2-a"; "t2-b"; "t2-c" ] in
  created t keys;
  detach t keys;
  rule t ("network connect --alias egress-proxy " ^ net "t2-b") (Fail "Error: broken");
  Proxy.attach_missing t.ctx;
  Proxy.attach_missing t.ctx;
  Alcotest.check strings "the others are attached" [ net "t2-a"; net "t2-c" ] (attached t);
  Alcotest.check strings "it says so, once" [ "proxy-detached" ] (kinds "t2-b");
  Alcotest.check strings "it alone" [] (kinds "t2-a" @ kinds "t2-c");
  let shown = Yojson.Safe.to_string (Problems.problems_json (name_of "t2-b")) in
  Alcotest.(check bool) "without Podman's words" false (Helpers.contains shown "broken");
  well t;
  Proxy.attach_missing t.ctx;
  Alcotest.check strings "then it is" (List.map net keys) (attached t);
  Alcotest.check strings "and no problem" [] (kinds "t2-b")

(* 7rk5ashr: another control's sandbox on the same Podman, its network
   labelled with that control's proxy. It is not ours to attach. *)
let test_another_controls () =
  run @@ fun t ->
  created t [ "t9-a"; "t9-b" ];
  change t (fun s ->
      {
        s with
        networks =
          List.map
            (fun (n : Standin_state.network) ->
              if n.network = net "t9-b" then
                { n with network_labels = ("abscind.egress-of", "0123456789ab") :: List.remove_assoc "abscind.egress-of" n.network_labels }
              else n)
            s.networks;
      });
  detach t [ "t9-a"; "t9-b" ];
  forget t;
  Proxy.attach_missing t.ctx;
  Alcotest.check strings "ours only" [ net "t9-a" ] (connects t);
  Alcotest.check strings "no problem for the other" [] (kinds "t9-b")

(* By someone else, as by a creation that started the proxy again. *)
let test_attached_elsewhere () =
  run @@ fun t ->
  created t [ "t3" ];
  detach t [ "t3" ];
  rule t "network connect" (Fail "Error: broken");
  Proxy.attach_missing t.ctx;
  Alcotest.check strings "detached" [ "proxy-detached" ] (kinds "t3");
  well t;
  Alcotest.(check (result unit string)) "attached" (Ok ()) (Proxy.connect_proxy t.ctx (net "t3"));
  forget t;
  Proxy.attach_missing t.ctx;
  Alcotest.check strings "found so" [] (connects t);
  Alcotest.check strings "no problem" [] (kinds "t3");
  (* Done, and an error all the same. *)
  detach t [ "t3" ];
  rule t "network connect" (Work_then_fail "Error: broken");
  Proxy.attach_missing t.ctx;
  Alcotest.check strings "it is attached" [] (kinds "t3")

(* The failure is the proxy's, not the network's: nothing about the sandbox. *)
let test_proxy_replaced () =
  run @@ fun t ->
  created t [ "t4" ];
  detach t [ "t4" ];
  let p = Option.get (proxy t) in
  rule t "network connect" (Fail "Error: no such container");
  let unfinished = Filename.concat t.ctx.state_dir "proxy-starting" in
  Result.get_ok (Files.write_private unfinished "");
  Proxy.attach_missing t.ctx;
  Alcotest.check strings "being started" [] (kinds "t4");
  Sys.remove unfinished;
  change t (fun s ->
      { s with containers = List.map (fun (c : Standin_state.container) -> if c.id = p.id then { c with state = "exited" } else c) s.containers });
  Proxy.attach_missing t.ctx;
  Alcotest.check strings "stopped" [] (kinds "t4")

let test_lock_held () =
  run @@ fun t ->
  created t [ "t5-a"; "t5-b" ];
  detach t [ "t5-a"; "t5-b" ];
  let release, set_release = Eio.Promise.create () in
  Eio.Fiber.both
    (fun () -> Context.with_lock t.ctx (name_of "t5-a") (fun () -> Eio.Promise.await release))
    (fun () ->
      Fun.protect ~finally:(fun () -> Eio.Promise.resolve set_release ()) @@ fun () ->
      Eio.Time.with_timeout_exn t.ctx.clock 5. (fun () -> Proxy.attach_missing t.ctx);
      Alcotest.check strings "not waited for" [ net "t5-b" ] (attached t);
      Alcotest.check strings "nor a problem" [] (kinds "t5-a"));
  Proxy.attach_missing t.ctx;
  Alcotest.check strings "the next time" [ net "t5-a"; net "t5-b" ] (attached t);
  Alcotest.check strings "no lock is left" [] (Locks.held t.ctx.locks)

(* A DELETE that could not remove the network answers 204. *)
let test_left_network () =
  run @@ fun t ->
  created t [ "t6" ];
  rule t "network rm" (Fail "Error: broken");
  Alcotest.(check int) "deleted" 204 (request t "DELETE" ("/v1/sandboxes/" ^ (name_of "t6" :> string))).status;
  Alcotest.(check bool) "the network is there" true
    (List.exists (fun (n : Standin_state.network) -> n.network = net "t6") (state t).networks);
  rule t "network connect" (Fail "Error: broken");
  forget t;
  Proxy.attach_missing t.ctx;
  Alcotest.check strings "not attached" [] (connects t);
  Alcotest.check strings "nothing is said of it" [] (kinds "t6")

(* Deleted after the listing, its network left, while another is attached. *)
let test_deleted_meanwhile () =
  run @@ fun t ->
  (* The latest is listed first. *)
  created t [ "t9-gone"; "t9-slow" ];
  detach t [ "t9-gone"; "t9-slow" ];
  change t (fun s ->
      {
        s with
        rules =
          [
            { which = Words ("network connect --alias egress-proxy " ^ net "t9-slow"); how = Slow 1.; deaf = false };
            { which = Words ("network rm " ^ net "t9-gone"); how = Fail "Error: broken"; deaf = false };
          ];
      });
  forget t;
  Eio.Fiber.both
    (fun () -> Proxy.attach_missing t.ctx)
    (fun () ->
      while connects t = [] do
        Eio.Time.sleep t.ctx.clock 0.01
      done;
      Alcotest.(check int) "deleted" 204 (request t "DELETE" ("/v1/sandboxes/" ^ (name_of "t9-gone" :> string))).status;
      Alcotest.check strings "while the other was being attached" [] (attached t));
  Alcotest.check strings "it is not attached" [ net "t9-slow" ] (connects t);
  Alcotest.check strings "nothing is said of it" [] (kinds "t9-gone")

(* What Podman cannot say: nothing raised, nothing cleared. *)
let test_unknown () =
  run @@ fun t ->
  created t [ "t7-a"; "t7-b" ];
  detach t [ "t7-a" ];
  rule t "network connect" (Fail "Error: broken");
  Proxy.attach_missing t.ctx;
  Alcotest.check strings "detached" [ "proxy-detached" ] (kinds "t7-a");
  ignore (Proxy.connect_proxy t.ctx (net "t7-a"));
  detach t [ "t7-b" ];
  List.iter
    (fun words ->
      rule t words (Fail "Error: broken");
      forget t;
      Proxy.attach_missing t.ctx;
      Alcotest.check strings (words ^ ": nothing done") [] (connects t);
      Alcotest.check strings (words ^ ": not cleared") [ "proxy-detached" ] (kinds "t7-a");
      Alcotest.check strings (words ^ ": not raised") [] (kinds "t7-b"))
    [ "NetworkSettings"; "ps --all" ]

let test_hanging () =
  clear_environment ();
  Eio_main.run @@ fun env ->
  with_control ~podman_deadline:10. ~speed:10. env @@ fun t ->
  created t [ "t8" ];
  detach t [ "t8" ];
  rule t "network connect" Hang;
  (match Proxy.attach_missing t.ctx with
  | () -> Alcotest.fail "it did not say that Podman hangs"
  | exception Podman.Hung _ -> ());
  Alcotest.check strings "it says so" [ "proxy-detached" ] (kinds "t8");
  Alcotest.check strings "its lock is free" [] (Locks.held t.ctx.locks);
  well t;
  Proxy.attach_missing t.ctx;
  Alcotest.check strings "then attached" [ net "t8" ] (attached t);
  Alcotest.check strings "and no problem" [] (kinds "t8")

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "proxy"
    [
      ( "the networks it is not on",
        [
          case "attached again" test_attached;
          case "one that cannot be" test_failing;
          case "attached by someone else" test_attached_elsewhere;
          case "another control's sandbox" test_another_controls;
          case "the proxy replaced meanwhile" test_proxy_replaced;
          case "its sandbox's lock held" test_lock_held;
          case "a network without its sandbox" test_left_network;
          case "its sandbox deleted meanwhile" test_deleted_meanwhile;
          case "Podman cannot say" test_unknown;
          case "Podman hangs" test_hanging;
        ] );
    ]
