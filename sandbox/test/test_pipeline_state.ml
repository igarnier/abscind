(* The pipeline's state and bases check, the parts without Podman (B1, B3).
   The repair of a real var/db.sqlite runs in sandbox/scripts/pipeline_check.sh,
   on rows a real failing build left. *)

open Pipeline_state

let d = "sha256:" ^ String.make 64 'a'
let d2 = "sha256:" ^ String.make 64 'b'

let test_freshness () =
  let check what expected f = Alcotest.(check string) what expected (describe ~tag:"T" f) in
  check "current" ("T is current (r@" ^ d ^ ")") (freshness ~committed:(Ok ("r@" ^ d)) ~resolved:(Ok ("r@" ^ d)));
  check "current, the repository spelled otherwise" ("T is current (r@" ^ d ^ ")")
    (freshness ~committed:(Ok ("r@" ^ d)) ~resolved:(Ok ("docker.io/r@" ^ d)));
  Alcotest.(check bool) "moved" true
    (match freshness ~committed:(Ok ("r@" ^ d)) ~resolved:(Ok ("r@" ^ d2)) with Moved _ -> true | _ -> false);
  Alcotest.(check bool) "not checked" true
    (match freshness ~committed:(Ok ("r@" ^ d)) ~resolved:(Error "down") with
    | Not_checked { error = "down"; _ } -> true
    | _ -> false);
  Alcotest.(check bool) "unreadable, whatever the tag says" true
    (match freshness ~committed:(Error "no line") ~resolved:(Ok ("r@" ^ d)) with Unreadable _ -> true | _ -> false);
  Alcotest.(check bool) "only current is current" true
    (is_current (freshness ~committed:(Ok ("r@" ^ d)) ~resolved:(Ok ("r@" ^ d)))
    && not (is_current (freshness ~committed:(Ok ("r@" ^ d)) ~resolved:(Error "x"))))

let test_exists () =
  let name = function Present -> "present" | Absent -> "absent" | Unknown _ -> "unknown" in
  let check what expected st = Alcotest.(check string) what expected (name (exists_of_status st)) in
  check "exit 0" "present" (Unix.WEXITED 0);
  check "exit 1: absent" "absent" (Unix.WEXITED 1);
  check "exit 125: Podman failed, not absent" "unknown" (Unix.WEXITED 125);
  check "killed" "unknown" (Unix.WSIGNALED 9)

let test_connection_of_key () =
  Alcotest.(check (option (option string))) "local" (Some None) (connection_of_key {|{"commit":"x","connection":null}|});
  Alcotest.(check (option (option string))) "named" (Some (Some "box")) (connection_of_key {|{"connection":"box"}|});
  Alcotest.(check (option (option string))) "none" None (connection_of_key {|{"commit":"x"}|});
  Alcotest.(check (option (option string))) "not JSON" None (connection_of_key "nope")

(* A second process is refused, naming the first; the first holds it. *)
let test_lock () =
  let dir = Filename.temp_dir "pipeline-lock" "" in
  match lock dir with
  | Error e -> Alcotest.fail e
  | Ok fd -> (
      let r, w = Unix.pipe () in
      match Unix.fork () with
      | 0 ->
          Unix.close r;
          let msg = match lock dir with Ok _ -> "locked" | Error e -> e in
          ignore (Unix.write_substring w msg 0 (String.length msg));
          Unix._exit 0
      | pid ->
          Unix.close w;
          let msg = In_channel.input_all (Unix.in_channel_of_descr r) in
          ignore (Unix.waitpid [] pid);
          Unix.close fd;
          let contains s sub =
            let n = String.length s and m = String.length sub in
            let rec at i = i + m <= n && (String.sub s i m = sub || at (i + 1)) in
            at 0
          in
          Alcotest.(check bool) ("refused, naming the first: " ^ msg) true
            (contains msg ("pid " ^ string_of_int (Unix.getpid ())));
          Sys.remove (Filename.concat dir "pipeline.lock");
          Sys.rmdir dir)

let () =
  Alcotest.run "pipeline_state"
    [
      ( "state",
        [
          Alcotest.test_case "freshness" `Quick test_freshness;
          Alcotest.test_case "image exists" `Quick test_exists;
          Alcotest.test_case "a key's connection" `Quick test_connection_of_key;
          Alcotest.test_case "one pipeline per state directory" `Quick test_lock;
        ] );
    ]
