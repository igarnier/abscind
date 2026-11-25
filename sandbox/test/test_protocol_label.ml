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
      Alcotest.(check bool) "HEAD's" true (Result.is_ok (Protocol_label.at ~repo "HEAD"))
  | _ -> print_endline "not in a git repository: skipped"

let () =
  Alcotest.run "protocol_label"
    [
      ( "protocol",
        [ Alcotest.test_case "of git show" `Quick test_of_git_show; Alcotest.test_case "at a commit" `Quick test_at ] );
    ]
