(* Path confinement and terminal environment for [Workspace]. *)

let with_workspace f =
  let base = Filename.temp_dir "ws-test" "" in
  let root = Filename.concat base "root" in
  Unix.mkdir root 0o755;
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ws =
    Workspace.create ~sw ~fs:(Eio.Stdenv.fs env)
      ~mgr:(Eio.Stdenv.process_mgr env) ~root ~output_limit:4096
  in
  f ~base ws

let is_error = function Ok _ -> false | Error _ -> true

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
  Alcotest.(check (result unit string)) "write target" (Ok ())
    (Workspace.write_text_file ws ~path:"sub/f.txt" ~content:"hi");
  Unix.symlink "sub" (Filename.concat root "rel");
  Alcotest.(check (result string string)) "relative symlink" (Ok "hi")
    (Workspace.read_text_file ws ~path:"rel/f.txt" ~line:None ~limit:None);
  Unix.symlink (Filename.concat root "sub") (Filename.concat root "abs");
  Alcotest.(check bool) "absolute symlink, even inside" true
    (is_error (Workspace.read_text_file ws ~path:"abs/f.txt" ~line:None ~limit:None))

let inside () =
  with_workspace @@ fun ~base:_ ws ->
  let root = Workspace.root ws in
  Alcotest.(check (result string string)) "root" (Ok root) (Workspace.resolve ws ".");
  Alcotest.(check (result string string)) "normalized"
    (Ok (Filename.concat root "b/c.txt"))
    (Workspace.resolve ws "a/../b/./c.txt");
  Alcotest.(check (result unit string)) "write nested" (Ok ())
    (Workspace.write_text_file ws ~path:"d/e/f.txt" ~content:"hi");
  Alcotest.(check (result string string)) "read back" (Ok "hi")
    (Workspace.read_text_file ws ~path:"d/e/f.txt" ~line:None ~limit:None)

let env_override () =
  Unix.putenv "WS_TEST_VAR" "inherited";
  with_workspace @@ fun ~base:_ ws ->
  match
    Workspace.create_terminal ws ~command:"sh"
      ~args:[ "-c"; "printf %s \"$WS_TEST_VAR\"" ]
      ~env:[ ("WS_TEST_VAR", "override") ] ~cwd:None ~output_byte_limit:None
  with
  | Error e -> Alcotest.fail e
  | Ok terminal_id -> (
      ignore (Workspace.wait_for_exit ws ~terminal_id);
      match Workspace.output ws ~terminal_id with
      | Error e -> Alcotest.fail e
      | Ok (output, _, _) ->
          Alcotest.(check string) "override wins" "override" output;
          ignore (Workspace.release ws ~terminal_id))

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
    | Error e -> Alcotest.fail e
  in
  let exited = start [ "-c"; "exit 3" ] in
  Alcotest.(check (result exit_status string)) "exit code"
    (Ok (Exited 3)) (Workspace.wait_for_exit ws ~terminal_id:exited);
  let killed = start [ "-c"; "sleep 10" ] in
  ignore (Workspace.kill ws ~terminal_id:killed);
  Alcotest.(check (result exit_status string)) "killed"
    (Ok (Signaled Sys.sigkill)) (Workspace.wait_for_exit ws ~terminal_id:killed);
  List.iter (fun terminal_id -> ignore (Workspace.release ws ~terminal_id))
    [ exited; killed ]

let () =
  Alcotest.run "workspace"
    [
      ( "confinement",
        [
          Alcotest.test_case "escapes are rejected" `Quick escapes;
          Alcotest.test_case "paths inside resolve" `Quick inside;
          Alcotest.test_case "symlinks inside" `Quick symlinks_inside;
        ] );
      ( "terminal",
        [
          Alcotest.test_case "env override" `Quick env_override;
          Alcotest.test_case "exit statuses" `Quick exit_statuses;
        ] );
    ]
