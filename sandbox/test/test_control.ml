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

let read path = In_channel.with_open_bin path In_channel.input_all
let entries dir = Sys.readdir dir |> Array.to_list |> List.sort compare
let perm path = (Unix.stat path).st_perm

let test_write_private () =
  let dir = Filename.temp_dir "test_control" "" in
  let f = Filename.concat dir "f" in
  Alcotest.(check (result unit string)) "written" (Ok ()) (Files.write_private f "one");
  Alcotest.(check string) "its contents" "one" (read f);
  Alcotest.(check int) "only we can read it" 0 (perm f land 0o077);
  (* Replacing a file another mode made. *)
  Unix.chmod f 0o644;
  Alcotest.(check (result unit string)) "rewritten" (Ok ()) (Files.write_private f "two");
  Alcotest.(check string) "the new contents" "two" (read f);
  Alcotest.(check int) "only we can read it, again" 0 (perm f land 0o077);
  Alcotest.(check (list string)) "no temporary file" [ "f" ] (entries dir);
  Alcotest.(check (result unit string)) "with another mode" (Ok ()) (Files.write ~perm:0o644 f "two");
  Alcotest.(check int) "that mode" 0o644 (perm f land 0o777);
  (* A directory we cannot write to: an Error, and the old file whole. *)
  if Unix.geteuid () <> 0 then (
    Unix.chmod dir 0o500;
    let r = Files.write_private f "three" in
    Unix.chmod dir 0o700;
    Alcotest.(check bool) "an unwritable directory is an Error" true (Result.is_error r);
    Alcotest.(check string) "the old file is whole" "two" (read f);
    Alcotest.(check (list string)) "nothing else is left" [ "f" ] (entries dir));
  Alcotest.(check bool) "a missing directory is an Error" true
    (Result.is_error (Files.write_private (Filename.concat dir "missing/f") "x"));
  (* A failure once the temporary file exists (the rename, onto a non-empty
     directory): an Error, and the temporary file removed. *)
  let d = Filename.concat dir "d" in
  Unix.mkdir d 0o700;
  Out_channel.with_open_bin (Filename.concat d "x") (fun _ -> ());
  Alcotest.(check bool) "a failed rename is an Error" true (Result.is_error (Files.write_private d "y"));
  Alcotest.(check (list string)) "no temporary file after it" [ "d"; "f" ] (entries dir);
  Sys.remove (Filename.concat d "x");
  Unix.rmdir d;
  Sys.remove f;
  Unix.rmdir dir

let test_remove_temporaries () =
  let dir = Filename.temp_dir "test_control" "" in
  let touch name = Out_channel.with_open_bin (Filename.concat dir name) (fun _ -> ()) in
  List.iter touch [ ".token.a1b2c3.tmp"; ".tmp"; "keep.tmp"; ".hidden"; "token" ];
  Files.remove_temporaries dir;
  Alcotest.(check (list string)) "only write_private's temporary files go" [ ".hidden"; ".tmp"; "keep.tmp"; "token" ]
    (entries dir);
  List.iter (fun n -> Sys.remove (Filename.concat dir n)) (entries dir);
  Unix.rmdir dir

let () =
  Alcotest.run "control"
    [
      ("locks", [ Alcotest.test_case "a raise leaves the lock usable" `Quick test_lock_after_raise ]);
      ( "files",
        [
          Alcotest.test_case "write_private" `Quick test_write_private;
          Alcotest.test_case "remove_temporaries" `Quick test_remove_temporaries;
        ] );
    ]
