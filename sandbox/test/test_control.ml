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

(* Commands under a limit: sh in podman's place. *)
let with_limited f =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let run ?stdin ~limit ~grace script =
    let t0 = Eio.Time.now clock in
    let r =
      match Limited.run (Eio.Stdenv.process_mgr env) ~clock ~limit ~grace ?stdin [ "sh"; "-c"; script ] with
      | Ok out -> "ok " ^ out
      | Error { Limited.exited; message } ->
          Printf.sprintf "error %s: %s" (match exited with Some n -> string_of_int n | None -> "-") message
      | exception Limited.Late -> "late"
    in
    (r, Eio.Time.now clock -. t0)
  in
  f run

let between what lo hi t = if t < lo || t > hi then Alcotest.failf "%s: %.2f s, not between %g and %g" what t lo hi

(* The pid a script wrote to [file]: whether that process is still there. *)
let running file =
  match Unix.kill (int_of_string (String.trim (In_channel.with_open_bin file In_channel.input_all))) 0 with
  | () -> true
  | exception Unix.Unix_error (Unix.ESRCH, _, _) -> false

let test_in_time () =
  with_limited @@ fun run ->
  let is what want script = Alcotest.(check string) what want (fst (run ~limit:10. ~grace:1. script)) in
  is "its stdout" "ok out\n" "echo out; echo err >&2";
  is "its stderr as the error" "error 3: err" "echo out; echo err >&2; exit 3";
  Alcotest.(check string) "its stdin" "ok in" (fst (run ~stdin:"in" ~limit:10. ~grace:1. "cat"));
  let starts what prefix script =
    let r = fst (run ~limit:10. ~grace:1. script) in
    if not (String.starts_with ~prefix r && String.length r > String.length prefix) then Alcotest.failf "%s: %s" what r
  in
  starts "a failure without a word" "error 3: " "exit 3";
  starts "a signal, which is no status" "error -: " "kill -KILL $$"

let test_ends_on_sigterm () =
  with_limited @@ fun run ->
  let marks = Filename.temp_file "test_control" "" in
  (* Ends well within the grace: late all the same, and not killed. *)
  let r, t = run ~limit:0.3 ~grace:20. (Printf.sprintf "trap 'echo ended > %s; exit 0' TERM; while :; do sleep 0.05; done" marks) in
  Alcotest.(check string) "late" "late" r;
  between "it took" 0.3 10. t;
  Alcotest.(check string) "it ended by itself" "ended\n" (In_channel.with_open_bin marks In_channel.input_all);
  Sys.remove marks

let test_ignores_sigterm () =
  with_limited @@ fun run ->
  let pid = Filename.temp_file "test_control" "" in
  let r, t = run ~limit:0.3 ~grace:0.5 (Printf.sprintf "trap '' TERM; echo $$ > %s; while :; do sleep 0.05; done" pid) in
  Alcotest.(check string) "late" "late" r;
  between "it took" 0.8 10. t;
  Alcotest.(check bool) "its process is gone" false (running pid);
  Sys.remove pid

let test_output_kept_open () =
  with_limited @@ fun run ->
  (* The command ends at once; what it left behind holds stdout and stderr,
     or stderr alone. *)
  List.iter
    (fun (what, script) ->
      let r, t = run ~limit:0.3 ~grace:0.3 script in
      Alcotest.(check string) what "late" r;
      between what 0.3 2.5 t)
    [ ("both", "sleep 3 & exit 0"); ("stderr alone", "sleep 3 > /dev/null & exit 0") ]

let test_lock_after_late () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let locks = Locks.create () in
  let hang () = Limited.run (Eio.Stdenv.process_mgr env) ~clock ~limit:0.3 ~grace:0.3 [ "sleep"; "100" ] in
  let t0 = Eio.Time.now clock in
  let second = ref 0. in
  Eio.Fiber.both
    (fun () ->
      match Locks.with_lock locks "a" hang with
      | _ -> Alcotest.fail "a command that never ends returned"
      | exception Limited.Late -> ())
    (fun () -> Locks.with_lock locks "a" (fun () -> second := Eio.Time.now clock -. t0));
  between "the second operation ran after" 0.3 10. !second;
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
      ( "limited",
        [
          Alcotest.test_case "in time" `Quick test_in_time;
          Alcotest.test_case "late, and ends on SIGTERM" `Quick test_ends_on_sigterm;
          Alcotest.test_case "late, and ignores SIGTERM" `Quick test_ignores_sigterm;
          Alcotest.test_case "ended, its output kept open" `Quick test_output_kept_open;
          Alcotest.test_case "the lock is free after it" `Quick test_lock_after_late;
        ] );
      ("locks", [ Alcotest.test_case "a raise leaves the lock usable" `Quick test_lock_after_raise ]);
      ( "files",
        [
          Alcotest.test_case "write_private" `Quick test_write_private;
          Alcotest.test_case "remove_temporaries" `Quick test_remove_temporaries;
        ] );
    ]
