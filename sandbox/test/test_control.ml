(* control's pieces that can be tested without Podman. *)

let test_lock_after_raise () =
  Eio_main.run @@ fun _ ->
  let locks = Locks.create () in
  let log = ref [] in
  let note s = log := s :: !log in
  Eio.Fiber.both
    (fun () ->
      match
        Locks.with_lock locks "a" (fun () ->
            note "first holds";
            (* Let the second queue up on the lock. *)
            Eio.Fiber.yield ();
            failwith "the operation failed")
      with
      | () -> note "first returned"
      | exception Failure _ -> note "first raised")
    (fun () ->
      match Locks.with_lock locks "a" (fun () -> note "second holds") with
      | () -> note "second returned"
      | exception Eio.Mutex.Poisoned _ -> note "second: poisoned");
  (match Locks.with_lock locks "a" (fun () -> note "third holds") with
  | () -> ()
  | exception Eio.Mutex.Poisoned _ -> note "third: poisoned");
  Alcotest.(check (list string))
    "the operations after the raise run"
    [ "first holds"; "first raised"; "second holds"; "second returned"; "third holds" ]
    (List.rev !log);
  Alcotest.(check (list string)) "no entry is left" [] (Locks.held locks)

let () =
  Alcotest.run "control"
    [ ("locks", [ Alcotest.test_case "a raise leaves the lock usable" `Quick test_lock_after_raise ]) ]
