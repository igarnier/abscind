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

(* B3: a base's committed digest, from the Containerfile at the commit. *)
let test_containerfile_base () =
  let f text = Protocol_label.containerfile_base_of_git_show "DEBIAN_BASE" (Unix.WEXITED 0) text in
  let d = "docker.io/library/debian@sha256:" ^ String.make 64 'a' in
  Alcotest.check ok "the line" (Ok d) (f ("# x\nARG OPAM_BASE=o@sha256:" ^ String.make 64 'b' ^ "\nARG DEBIAN_BASE=" ^ d ^ "\nFROM x\nARG DEBIAN_BASE\n"));
  let error what r = Alcotest.(check bool) what true (Result.is_error r) in
  error "git failed" (Protocol_label.containerfile_base_of_git_show "DEBIAN_BASE" (Unix.WEXITED 128) "");
  error "missing" (f "ARG DEBIAN_BASE\n");
  error "by tag" (f "ARG DEBIAN_BASE=docker.io/library/debian:bookworm-slim\n");
  error "short digest" (f "ARG DEBIAN_BASE=debian@sha256:abc\n");
  error "not sha256" (f ("ARG DEBIAN_BASE=debian@sha512:" ^ String.make 64 'a' ^ "\n"));
  error "no repository" (f ("ARG DEBIAN_BASE=@sha256:" ^ String.make 64 'a' ^ "\n"));
  error "twice" (f ("ARG DEBIAN_BASE=" ^ d ^ "\nARG DEBIAN_BASE=" ^ d ^ "\n"))

(* The real Containerfile, from the source tree (a copy in _build, see
   ./dune): both bases must be read Ok, or a bump that leaves a line the
   reader refuses would only show as a warning in the pipeline's log. *)
let test_real_containerfile () =
  let text = In_channel.with_open_text "../Containerfile" In_channel.input_all in
  List.iter
    (fun name ->
      match Protocol_label.containerfile_base_of_git_show name (Unix.WEXITED 0) text with
      | Ok v -> Alcotest.(check bool) (name ^ " by digest") true (Protocol_label.digest_ref v)
      | Error e -> Alcotest.fail e)
    [ "OPAM_BASE"; "DEBIAN_BASE" ]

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
      Alcotest.(check bool) "HEAD's opam-repository" true (Result.is_ok (Protocol_label.opam_repository_at ~repo "HEAD"));
      (* HEAD's Containerfile has them by digest from B3c on. *)
      Alcotest.(check bool) "the root commit has no based Containerfile" true
        (Result.is_error (Protocol_label.containerfile_base_at "DEBIAN_BASE" ~repo root))
  | _ -> print_endline "not in a git repository: skipped"

let () =
  Alcotest.run "protocol_label"
    [
      ( "protocol",
        [ Alcotest.test_case "of git show" `Quick test_of_git_show; Alcotest.test_case "at a commit" `Quick test_at;
          Alcotest.test_case "the opam-repository commit" `Quick test_opam_repository;
          Alcotest.test_case "a base's committed digest" `Quick test_containerfile_base;
          Alcotest.test_case "the Containerfile's own bases" `Quick test_real_containerfile ] );
    ]
