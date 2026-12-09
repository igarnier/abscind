(* The cgroup files' formats, on plain files in a temporary directory (a
   real cgroup file system is api_check's and the adapter's tests'). *)

(* Removed at exit, with what the tests put there. *)
let dirs = ref []

let () =
  at_exit (fun () ->
      List.iter
        (fun d ->
          Array.iter
            (fun f ->
              let p = Filename.concat d f in
              if Sys.is_directory p then Sys.rmdir p else Sys.remove p)
            (Sys.readdir d);
          Sys.rmdir d)
        !dirs)

let tmpdir () =
  let d = Filename.temp_dir "test_cgroup" "" in
  dirs := d :: !dirs;
  List.iter (fun f -> Out_channel.with_open_bin (Filename.concat d f) (fun _ -> ())) [ "cgroup.procs"; "cgroup.kill"; "cgroup.max.descendants"; "cgroup.max.depth" ];
  d

let contents d f = In_channel.with_open_bin (Filename.concat d f) In_channel.input_all
let set d f s = Out_channel.with_open_bin (Filename.concat d f) (fun oc -> output_string oc s)
let ok = function Ok x -> x | Error e -> Alcotest.fail e

let available () =
  let d = tmpdir () in
  Alcotest.(check bool) "at the namespace's root, writable" true (Result.is_ok (Cgroup.available ~self_cgroup:"0::/\n" d));
  Alcotest.(check bool) "not at the root" false (Result.is_ok (Cgroup.available ~self_cgroup:"0::/user.slice/x.scope\n" d));
  Alcotest.(check bool) "no such directory" false (Result.is_ok (Cgroup.available ~self_cgroup:"0::/" (Filename.concat d "none")))

let writes () =
  let d = tmpdir () in
  ok (Cgroup.enter d);
  Alcotest.(check string) "enter: this process" "0" (contents d "cgroup.procs");
  ok (Cgroup.kill d);
  Alcotest.(check string) "kill" "1" (contents d "cgroup.kill");
  ok (Cgroup.limit d ~descendants:64 ~depth:2);
  Alcotest.(check (pair string string)) "limits" ("64", "2") (contents d "cgroup.max.descendants", contents d "cgroup.max.depth");
  Alcotest.(check bool) "a missing file is an error" false (Result.is_ok (Cgroup.enter (Filename.concat d "none")))

let populated () =
  let d = tmpdir () in
  set d "cgroup.events" "populated 1\nfrozen 0\n";
  Alcotest.(check (result bool string)) "populated" (Ok true) (Cgroup.populated d);
  set d "cgroup.events" "frozen 0\npopulated 0\n";
  Alcotest.(check (result bool string)) "empty, in any order" (Ok false) (Cgroup.populated d);
  set d "cgroup.events" "frozen 0\n";
  Alcotest.(check bool) "no such line" false (Result.is_ok (Cgroup.populated d))

let wait_empty () =
  let d = tmpdir () in
  set d "cgroup.events" "populated 1\n";
  let slept = ref 0 in
  let sleep _ =
    incr slept;
    if !slept = 3 then set d "cgroup.events" "populated 0\n"
  in
  Alcotest.(check bool) "empties after three polls" true (Cgroup.wait_empty ~sleep ~timeout:1. d);
  Alcotest.(check int) "three sleeps" 3 !slept;
  set d "cgroup.events" "populated 1\n";
  Alcotest.(check bool) "never empty: false at the timeout" false (Cgroup.wait_empty ~sleep:ignore ~timeout:0.1 d)

let make_children () =
  let d = tmpdir () in
  let made p = match Cgroup.make p with Ok () -> () | Error `Exists -> Alcotest.fail "exists" | Error (`Failed e) -> Alcotest.fail e in
  let old = Unix.umask 0o077 in
  made (Filename.concat d "b");
  ignore (Unix.umask old);
  Alcotest.(check int) "0755, whatever the umask" 0o755 (Unix.stat (Filename.concat d "b")).Unix.st_perm;
  made (Filename.concat d "a");
  (match Cgroup.make (Filename.concat d "a") with Error `Exists -> () | _ -> Alcotest.fail "made twice");
  Alcotest.(check (list string)) "children: directories, sorted" [ Filename.concat d "a"; Filename.concat d "b" ] (ok (Cgroup.children d));
  ok (Cgroup.remove (Filename.concat d "a"));
  ok (Cgroup.remove (Filename.concat d "a"));
  Alcotest.(check (list string)) "removed, and absent is fine" [ Filename.concat d "b" ] (ok (Cgroup.children d));
  Alcotest.(check bool) "an unreadable directory is an error" false (Result.is_ok (Cgroup.children (Filename.concat d "none")));
  Alcotest.(check bool) "so is removing below it" false
    (Result.is_ok (Cgroup.remove_below ~sleep:ignore ~timeout:0.1 (Filename.concat d "none")))

let () =
  Alcotest.run "cgroup"
    [
      ( "cgroup",
        [
          Alcotest.test_case "available" `Quick available;
          Alcotest.test_case "writes" `Quick writes;
          Alcotest.test_case "populated" `Quick populated;
          Alcotest.test_case "wait_empty" `Quick wait_empty;
          Alcotest.test_case "make, children, remove" `Quick make_children;
        ] );
    ]
