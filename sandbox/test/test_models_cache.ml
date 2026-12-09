(* The agents' model lists (f2n0myx4): one fetch at a time per agent, a
   miss fetched again at most once a minute, a failure keeping the last
   list. On a stub fetch that counts its calls, and a mock clock. *)

let vibe = Option.get (Agent.find "vibe")
let model id = { Models.id; name = id; other_names = []; behind_plan = false }

type stub = {
  calls : int ref;  (* Vibe's fetches. *)
  answer : (Models.model list, string) result ref;
  gate : unit Eio.Promise.t option ref;  (* When set, a fetch waits for it. *)
}

let with_cache f =
  Eio_mock.Backend.run @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio_mock.Clock.make () in
  let s = { calls = ref 0; answer = ref (Ok []); gate = ref None } in
  (* Vibe's fetches only: refresh fetches claude's list too. *)
  let fetch (a : Agent.t) =
    if a.name <> "vibe" then Error "not this test's"
    else (
      incr s.calls;
      Option.iter Eio.Promise.await !(s.gate);
      !(s.answer))
  in
  f clock s (Models_cache.make ~sw ~clock ~fetch)

let check_result =
  Alcotest.testable
    (fun ppf -> function
      | `Listed -> Fmt.string ppf "Listed"
      | `No_list -> Fmt.string ppf "No_list"
      | `Unlisted l -> Fmt.pf ppf "Unlisted [%s]" (String.concat "; " l))
    ( = )

let no_list () =
  with_cache @@ fun _ s t ->
  Alcotest.check check_result "nothing known" `No_list (Models_cache.check_model t vibe "anything");
  Alcotest.(check int) "no fetch" 0 !(s.calls)

let miss_refreshed () =
  with_cache @@ fun clock s t ->
  s.answer := Ok [ model "a" ];
  Models_cache.refresh t;
  Alcotest.(check int) "the first fetch" 1 !(s.calls);
  s.answer := Ok [ model "a"; model "b" ];
  Alcotest.check check_result "listed, no fetch" `Listed (Models_cache.check_model t vibe "a");
  Alcotest.(check int) "a hit fetches nothing" 1 !(s.calls);
  Eio_mock.Clock.set_time clock 61.;
  Alcotest.check check_result "a miss, fetched again: listed" `Listed (Models_cache.check_model t vibe "b");
  Alcotest.(check int) "one more fetch" 2 !(s.calls)

let miss_recent () =
  with_cache @@ fun clock s t ->
  s.answer := Ok [ model "a" ];
  Models_cache.refresh t;
  s.answer := Ok [ model "a"; model "b" ];
  Eio_mock.Clock.set_time clock 59.;
  Alcotest.check check_result "within a minute: unlisted, from the list kept"
    (`Unlisted [ "default"; "mistral-large-4-0"; "mistral-medium-3.5"; "a" ])
    (Models_cache.check_model t vibe "b");
  Alcotest.(check int) "no fetch" 1 !(s.calls)

let concurrent () =
  with_cache @@ fun clock s t ->
  s.answer := Ok [ model "a" ];
  Models_cache.refresh t;
  Eio_mock.Clock.set_time clock 100.;
  s.answer := Ok [ model "a"; model "b" ];
  let gate, open_gate = Eio.Promise.create () in
  s.gate := Some gate;
  let r1 = ref `No_list and r2 = ref `No_list in
  Eio.Fiber.all
    [
      (fun () -> r1 := Models_cache.check_model t vibe "b");
      (fun () -> r2 := Models_cache.check_model t vibe "b");
      (* And the hourly refresh, due meanwhile, joins it too. *)
      (fun () ->
        Eio_mock.Clock.set_time clock 4000.;
        Models_cache.refresh t);
      (fun () ->
        Eio.Fiber.yield ();
        Eio.Promise.resolve open_gate ());
    ];
  Alcotest.check check_result "first" `Listed !r1;
  Alcotest.check check_result "second" `Listed !r2;
  Alcotest.(check int) "one fetch for all three" 2 !(s.calls)

let first_fetch_joined () =
  with_cache @@ fun _ s t ->
  s.answer := Ok [ model "a" ];
  let gate, open_gate = Eio.Promise.create () in
  s.gate := Some gate;
  let r = ref `No_list in
  Eio.Fiber.all
    [
      (fun () -> Models_cache.refresh t);
      (fun () -> r := Models_cache.check_model t vibe "b");
      (fun () ->
        Eio.Fiber.yield ();
        Eio.Promise.resolve open_gate ());
    ];
  Alcotest.check check_result "the first list, waited for"
    (`Unlisted [ "default"; "mistral-large-4-0"; "mistral-medium-3.5"; "a" ])
    !r;
  Alcotest.(check int) "one fetch" 1 !(s.calls)

let failure_keeps () =
  with_cache @@ fun clock s t ->
  s.answer := Ok [ model "a" ];
  Models_cache.refresh t;
  Eio_mock.Clock.set_time clock 100.;
  s.answer := Error "down";
  Alcotest.check check_result "a failed fetch: the last list"
    (`Unlisted [ "default"; "mistral-large-4-0"; "mistral-medium-3.5"; "a" ])
    (Models_cache.check_model t vibe "b");
  Alcotest.(check int) "fetched" 2 !(s.calls);
  Alcotest.check check_result "still listed" `Listed (Models_cache.check_model t vibe "a");
  match Models_cache.models_for t vibe with
  | Some (_, "api") -> ()
  | _ -> Alcotest.fail "the list was dropped"

let raising_fetch () =
  Eio_mock.Backend.run @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio_mock.Clock.make () in
  let t = Models_cache.make ~sw ~clock ~fetch:(fun _ -> failwith "boom") in
  Models_cache.refresh t;
  Alcotest.check check_result "a fetch that raises: nothing known" `No_list (Models_cache.check_model t vibe "a")

let () =
  Alcotest.run "models_cache"
    [
      ( "models_cache",
        [
          Alcotest.test_case "no list: nothing known" `Quick no_list;
          Alcotest.test_case "a miss fetches once" `Quick miss_refreshed;
          Alcotest.test_case "a miss within a minute: no fetch" `Quick miss_recent;
          Alcotest.test_case "concurrent misses: one fetch" `Quick concurrent;
          Alcotest.test_case "the first fetch in flight is joined" `Quick first_fetch_joined;
          Alcotest.test_case "a failure keeps the list" `Quick failure_keeps;
          Alcotest.test_case "a fetch that raises" `Quick raising_fetch;
        ] );
    ]
