(* B4: the pipeline's interface number, an Error rather than an empty
   label. *)

let ok = Alcotest.(result string string)

let test_of_git_show () =
  let f = Protocol_label.of_git_show in
  Alcotest.check ok "a number" (Ok "1") (f (Unix.WEXITED 0) "1\n");
  Alcotest.check ok "dotted" (Ok "1.2") (f (Unix.WEXITED 0) " 1.2 ");
  let error what r = Alcotest.(check bool) what true (Result.is_error r) in
  error "git failed (no such file at the commit)" (f (Unix.WEXITED 128) "");
  error "killed" (f (Unix.WSIGNALED 9) "");
  error "empty" (f (Unix.WEXITED 0) "");
  error "blank" (f (Unix.WEXITED 0) " \n");
  error "not a number" (f (Unix.WEXITED 0) "one\n");
  error "two lines" (f (Unix.WEXITED 0) "1\n2\n");
  error "a dot" (f (Unix.WEXITED 0) ".");
  error "two dots" (f (Unix.WEXITED 0) "..");
  error "an empty part" (f (Unix.WEXITED 0) "1..2");
  error "a leading dot" (f (Unix.WEXITED 0) ".1");
  error "a trailing dot" (f (Unix.WEXITED 0) "1.")

(* B3: agent/deps/opam-repository at the commit, for the image's label. *)
let test_opam_repository () =
  let f = Protocol_label.opam_repository_of_git_show in
  let c = "ce06de0a9f87a983e75a4056150b96050b4abf3f" in
  Alcotest.check ok "a commit" (Ok c) (f (Unix.WEXITED 0) (c ^ "\n"));
  Alcotest.check ok "with comments" (Ok c) (f (Unix.WEXITED 0) ("# the pinned commit\n" ^ c ^ "  # ok\n"));
  let error what r = Alcotest.(check bool) what true (Result.is_error r) in
  error "git failed" (f (Unix.WEXITED 128) "");
  error "killed" (f (Unix.WSIGNALED 9) "");
  error "empty" (f (Unix.WEXITED 0) "");
  error "short" (f (Unix.WEXITED 0) "ce06de0\n");
  error "uppercase" (f (Unix.WEXITED 0) (String.uppercase_ascii c));
  error "two commits" (f (Unix.WEXITED 0) (c ^ "\n" ^ c ^ "\n"));
  error "not hex" (f (Unix.WEXITED 0) (String.make 40 'g'))

(* Against this repository, when there is one (an exported copy has no
   .git): its root commit predates agent/PROTOCOL. *)
let test_at () =
  let ic = Unix.open_process_args_in "git" [| "git"; "rev-parse"; "--show-toplevel" |] in
  let top = In_channel.input_line ic in
  match (Unix.close_process_in ic, top) with
  | Unix.WEXITED 0, Some repo ->
      let ic = Unix.open_process_args_in "git" [| "git"; "-C"; repo; "rev-list"; "--max-parents=0"; "HEAD" |] in
      let root = Option.get (In_channel.input_line ic) in
      ignore (Unix.close_process_in ic);
      Alcotest.(check bool) "a commit without agent/PROTOCOL" true (Result.is_error (Protocol_label.at ~repo root));
      Alcotest.(check bool) "HEAD's" true (Result.is_ok (Protocol_label.at ~repo "HEAD"));
      Alcotest.(check bool) "HEAD's opam-repository" true (Result.is_ok (Protocol_label.opam_repository_at ~repo "HEAD"))
  | _ -> print_endline "not in a git repository: skipped"

let () =
  Alcotest.run "protocol_label"
    [
      ( "protocol",
        [ Alcotest.test_case "of git show" `Quick test_of_git_show; Alcotest.test_case "at a commit" `Quick test_at;
          Alcotest.test_case "the opam-repository commit" `Quick test_opam_repository ] );
    ]
