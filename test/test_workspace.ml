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
  Alcotest.(check bool) "parent" true (is_error (Workspace.resolve ws "../x"));
  Alcotest.(check bool) "absolute" true (is_error (Workspace.resolve ws "/etc/passwd"));
  Alcotest.(check bool) "via missing dir" true
    (is_error (Workspace.resolve ws "nope/../../x"));
  Alcotest.(check bool) "write via missing dir" true
    (is_error
       (Workspace.write_text_file ws ~path:"nope/../../escaped.txt" ~content:"x"));
  Alcotest.(check bool) "nothing written outside" false
    (Sys.file_exists (Filename.concat base "escaped.txt"));
  Unix.symlink base (Filename.concat (Workspace.root ws) "link");
  Alcotest.(check bool) "symlink to outside" true
    (is_error (Workspace.resolve ws "link/new/file.txt"))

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

let () =
  Alcotest.run "workspace"
    [
      ( "confinement",
        [
          Alcotest.test_case "escapes are rejected" `Quick escapes;
          Alcotest.test_case "paths inside resolve" `Quick inside;
        ] );
      ("terminal", [ Alcotest.test_case "env override" `Quick env_override ]);
    ]
