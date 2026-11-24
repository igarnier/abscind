(* Path confinement and terminal environment for [Workspace]. *)

let with_workspace f =
  let base = Filename.temp_dir "ws-test" "" in
  let root = Filename.concat base "root" in
  Unix.mkdir root 0o755;
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ws =
    Workspace.create ~sw ~fs:(Eio.Stdenv.fs env)
      ~mgr:(Eio.Stdenv.process_mgr env) ~root ~output_limit:4096 ()
  in
  f ~base ws

let is_error = function Ok _ -> false | Error _ -> true

let error =
  Alcotest.testable
    (fun ppf e -> Format.pp_print_string ppf (Workspace.error_message e))
    ( = )


let escapes () =
  with_workspace @@ fun ~base ws ->
  let root = Workspace.root ws in
  Alcotest.(check bool) "parent" true (is_error (Workspace.resolve ws "../x"));
  Alcotest.(check bool) "absolute" true (is_error (Workspace.resolve ws "/etc/passwd"));
  Alcotest.(check bool) "via missing dir" true
    (is_error (Workspace.resolve ws "nope/../../x"));
  Alcotest.(check bool) "climbs out and back" true
    (is_error (Workspace.resolve ws (root ^ "/../root/x")));
  Alcotest.(check bool) "write via missing dir" true
    (is_error
       (Workspace.write_text_file ws ~path:"nope/../../escaped.txt" ~content:"x"));
  Alcotest.(check bool) "nothing written outside" false
    (Sys.file_exists (Filename.concat base "escaped.txt"));
  (* Symlinks are only caught on access, by the Eio directory handle. *)
  Out_channel.with_open_bin (Filename.concat base "secret") (fun oc ->
      output_string oc "secret");
  Unix.symlink base (Filename.concat root "out");
  Alcotest.(check bool) "read through symlink" true
    (is_error (Workspace.read_text_file ws ~path:"out/secret" ~line:None ~limit:None));
  Alcotest.(check bool) "write through symlink" true
    (is_error (Workspace.write_text_file ws ~path:"out/new.txt" ~content:"x"));
  Alcotest.(check bool) "nothing written through symlink" false
    (Sys.file_exists (Filename.concat base "new.txt"));
  Alcotest.(check bool) "terminal cwd through symlink" true
    (is_error
       (Workspace.create_terminal ws ~command:"true" ~args:[] ~env:[]
          ~cwd:(Some "out") ~output_byte_limit:None))

let symlinks_inside () =
  with_workspace @@ fun ~base:_ ws ->
  let root = Workspace.root ws in
  Alcotest.(check (result unit error)) "write target" (Ok ())
    (Workspace.write_text_file ws ~path:"sub/f.txt" ~content:"hi");
  Unix.symlink "sub" (Filename.concat root "rel");
  Alcotest.(check (result string error)) "relative symlink" (Ok "hi")
    (Workspace.read_text_file ws ~path:"rel/f.txt" ~line:None ~limit:None);
  Unix.symlink (Filename.concat root "sub") (Filename.concat root "abs");
  Alcotest.(check bool) "absolute symlink, even inside" true
    (is_error (Workspace.read_text_file ws ~path:"abs/f.txt" ~line:None ~limit:None))

let inside () =
  with_workspace @@ fun ~base:_ ws ->
  let root = Workspace.root ws in
  Alcotest.(check (result string error)) "root" (Ok root) (Workspace.resolve ws ".");
  Alcotest.(check (result string error)) "normalized"
    (Ok (Filename.concat root "b/c.txt"))
    (Workspace.resolve ws "a/../b/./c.txt");
  Alcotest.(check (result unit error)) "write nested" (Ok ())
    (Workspace.write_text_file ws ~path:"d/e/f.txt" ~content:"hi");
  Alcotest.(check (result string error)) "read back" (Ok "hi")
    (Workspace.read_text_file ws ~path:"d/e/f.txt" ~line:None ~limit:None)

let env_override () =
  Unix.putenv "WS_TEST_VAR" "inherited";
  with_workspace @@ fun ~base:_ ws ->
  match
    Workspace.create_terminal ws ~command:"sh"
      ~args:[ "-c"; "printf %s \"$WS_TEST_VAR\"" ]
      ~env:[ ("WS_TEST_VAR", "override") ] ~cwd:None ~output_byte_limit:None
  with
  | Error e -> Alcotest.fail (Workspace.error_message e)
  | Ok terminal_id -> (
      ignore (Workspace.wait_for_exit ws ~terminal_id);
      match Workspace.output ws ~terminal_id with
      | Error e -> Alcotest.fail (Workspace.error_message e)
      | Ok (output, _, _) ->
          Alcotest.(check string) "override wins" "override" output;
          ignore (Workspace.release ws ~terminal_id))

(* A terminal's output limit is brought within 0 and the workspace's own
   (4096 here): a negative one keeps nothing, a huge one 4096 bytes, and
   neither brings the switch down (C8). *)
let output_limits () =
  with_workspace @@ fun ~base:_ ws ->
  let run limit =
    match
      Workspace.create_terminal ws ~command:"sh" ~args:[ "-c"; "head -c 5000 /dev/zero | tr '\\0' x" ]
        ~env:[] ~cwd:None ~output_byte_limit:(Some limit)
    with
    | Error e -> Alcotest.fail (Workspace.error_message e)
    | Ok terminal_id -> (
        ignore (Workspace.wait_for_exit ws ~terminal_id);
        match Workspace.output ws ~terminal_id with
        | Error e -> Alcotest.fail (Workspace.error_message e)
        | Ok (output, truncated, _) ->
            ignore (Workspace.release ws ~terminal_id);
            (String.length output, truncated))
  in
  Alcotest.(check (pair int bool)) "negative" (0, true) (run (-5));
  Alcotest.(check (pair int bool)) "huge" (4096, true) (run max_int);
  Alcotest.(check (pair int bool)) "within" (100, true) (run 100)

(* Each kind of failure is reported as such. *)
let errors () =
  with_workspace @@ fun ~base ws ->
  let root = Workspace.root ws in
  let read path = Workspace.read_text_file ws ~path ~line:None ~limit:None in
  let write path = Workspace.write_text_file ws ~path ~content:"x" in
  let terminal ?(command = "true") cwd =
    Workspace.create_terminal ws ~command ~args:[] ~env:[] ~cwd
      ~output_byte_limit:None
  in
  Alcotest.(check (result string error)) "outside"
    (Error (Outside_workspace "../x")) (read "../x");
  Alcotest.(check (result string error)) "missing"
    (Error (Not_found "nope")) (read "nope");
  Alcotest.(check (result unit error)) "file" (Ok ()) (write "f");
  Alcotest.(check (result string error)) "file as a directory"
    (Error (Not_a_directory "f/g")) (read "f/g");
  Alcotest.(check (result unit error)) "file as a parent"
    (Error (Not_a_directory "f/g/h")) (write "f/g/h");
  Unix.mkdir (Filename.concat root "d") 0o755;
  Alcotest.(check (result string error)) "read a directory"
    (Error (Is_a_directory "d")) (read "d");
  Alcotest.(check (result unit error)) "write a directory"
    (Error (Is_a_directory "d")) (write "d");
  Alcotest.(check (result unit error)) "write the root"
    (Error (Is_a_directory ".")) (write ".");
  Unix.symlink base (Filename.concat root "out");
  Alcotest.(check (result string error)) "symlink out"
    (Error (Permission_denied "out/x")) (read "out/x");
  Alcotest.(check (result string error)) "cwd missing"
    (Error (Not_found "nope")) (terminal (Some "nope"));
  Alcotest.(check (result string error)) "cwd is a file"
    (Error (Not_a_directory "f")) (terminal (Some "f"));
  Alcotest.(check (result string error)) "command not found"
    (Error (Command_not_found "no-such-command-xyz"))
    (terminal ~command:"no-such-command-xyz" None);
  Alcotest.(check (result unit error)) "unknown terminal"
    (Error (Unknown_terminal "term-99")) (Workspace.kill ws ~terminal_id:"term-99")

let exit_status =
  Alcotest.testable
    (fun ppf -> function
      | Workspace.Exited n -> Format.fprintf ppf "Exited %d" n
      | Signaled n -> Format.fprintf ppf "Signaled %d" n)
    ( = )

let exit_statuses () =
  with_workspace @@ fun ~base:_ ws ->
  let start args =
    match
      Workspace.create_terminal ws ~command:"sh" ~args ~env:[] ~cwd:None
        ~output_byte_limit:None
    with
    | Ok id -> id
    | Error e -> Alcotest.fail (Workspace.error_message e)
  in
  let exited = start [ "-c"; "exit 3" ] in
  Alcotest.(check (result exit_status error)) "exit code"
    (Ok (Exited 3)) (Workspace.wait_for_exit ws ~terminal_id:exited);
  let killed = start [ "-c"; "sleep 10" ] in
  ignore (Workspace.kill ws ~terminal_id:killed);
  Alcotest.(check (result exit_status error)) "killed"
    (Ok (Signaled Sys.sigkill)) (Workspace.wait_for_exit ws ~terminal_id:killed);
  List.iter (fun terminal_id -> ignore (Workspace.release ws ~terminal_id))
    [ exited; killed ]

(* fs/* through the helper (agentd fs), as agentd --agent-user does, here
   without changing user: the same answers and the same confinement. *)
let test_fs_helper () =
  let agentd = Filename.concat (Filename.dirname Sys.executable_name) "../apps/agentd/agentd.exe" in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let root = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "ws-helper-%d" (Unix.getpid ())) in
  Unix.mkdir root 0o755;
  let ws =
    Workspace.create ~fs_helper:[ agentd; "fs" ] ~sw ~fs:(Eio.Stdenv.fs env)
      ~mgr:(Eio.Stdenv.process_mgr env) ~root ~output_limit:4096 ()
  in
  let ok = function Ok x -> x | Error e -> Alcotest.fail (Workspace.error_message e) in
  ok (Workspace.write_text_file ws ~path:(Filename.concat root "d/f.txt") ~content:"one\ntwo\nthree");
  Alcotest.(check string) "round trip" "one\ntwo\nthree"
    (ok (Workspace.read_text_file ws ~path:(Filename.concat root "d/f.txt") ~line:None ~limit:None));
  Alcotest.(check string) "line and limit" "two"
    (ok (Workspace.read_text_file ws ~path:(Filename.concat root "d/f.txt") ~line:(Some 2) ~limit:(Some 1)));
  (match Workspace.read_text_file ws ~path:(Filename.concat root "nope") ~line:None ~limit:None with
  | Error (Workspace.Not_found _) -> ()
  | _ -> Alcotest.fail "a missing file");
  (match Workspace.write_text_file ws ~path:"/etc/x" ~content:"" with
  | Error (Workspace.Outside_workspace _) -> ()
  | _ -> Alcotest.fail "outside the workspace");
  ignore (Sys.command ("rm -rf " ^ Filename.quote root))

let () =
  Alcotest.run "workspace"
    [
      ( "confinement",
        [
          Alcotest.test_case "escapes are rejected" `Quick escapes;
          Alcotest.test_case "paths inside resolve" `Quick inside;
          Alcotest.test_case "errors are classified" `Quick errors;
          Alcotest.test_case "symlinks inside" `Quick symlinks_inside;
        ] );
      ( "terminal",
        [
          Alcotest.test_case "env override" `Quick env_override;
          Alcotest.test_case "output limits" `Quick output_limits;
          Alcotest.test_case "exit statuses" `Quick exit_statuses;
          Alcotest.test_case "fs through the helper" `Quick test_fs_helper;
        ] );
    ]
