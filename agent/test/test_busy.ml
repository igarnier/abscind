(* Busy (pt6w50dr): which processes in a sandbox are the agent's work, a
   fixture per rule. The pids: 1 the container's init; 10 agentd, under
   it; 20 the adapter agentd spawned. *)

open Busy

let p ?(zombie = false) pid ppid name = Read { pid; ppid; zombie; name }
let init = p 1 0 "catatonit"
let agentd = p 10 1 "agentd"
let adapter = p 20 10 "claude_adapter"
let roles ?(clients = []) ?(helpers = [ "claude"; "agentd" ]) () = { self = 10; clients; adapter = Some 20; helpers }
let base = [ init; agentd; adapter ]

let cls =
  Alcotest.testable
    (fun f c ->
      Format.pp_print_string f
        (match c with Excluded -> "Excluded" | Not_running -> "Not_running" | Resident -> "Resident" | Foreign -> "Foreign"))
    ( = )

(* The class of [e] in a scan of [base @ extra] (e among them). *)
let check ?clients ?helpers name extra e expected =
  Alcotest.check cls name expected (class_of (roles ?clients ?helpers ()) (base @ extra) e)

let machinery () =
  check "PID 1" [] init Excluded;
  check "agentd" [] agentd Excluded;
  (* agentd's ancestors, if it is not PID 1's child. *)
  let sh = p 5 1 "sh" and agentd' = p 10 5 "agentd" in
  Alcotest.check cls "an ancestor of agentd" Excluded
    (class_of (roles ()) [ init; sh; agentd'; adapter ] sh)

(* R2: each connected client and its ancestors (podman exec's timeout,
   whose parent is outside the namespace: ppid 0), and nothing else: the
   status read, and a host's attach, connected for as long as the host. *)
let the_read () =
  let timeout = p 30 0 "timeout" and attach = p 31 30 "agentd" in
  let sibling = p 32 30 "sh" in
  let scan = [ timeout; attach; sibling ] in
  check ~clients:[ 31 ] "the status client" scan attach Excluded;
  check ~clients:[ 31 ] "its timeout parent" scan timeout Excluded;
  check ~clients:[ 31 ] "a sibling of the client" scan sibling Foreign;
  check "without a client, the same timeout is foreign" scan timeout Foreign;
  (* A process podman exec started (ppid 0), not the read's. *)
  check ~clients:[ 31 ] "control's git, by podman exec" [ p 40 0 "git" ] (p 40 0 "git") Foreign;
  let host = p 33 0 "agentd" in
  check ~clients:[ 31; 33 ] "a host's attach, connected" (scan @ [ host ]) host Excluded;
  check ~clients:[ 31 ] "the same process, not connected" (scan @ [ host ]) host Foreign

(* R4: a zombie is not running, wherever it is. *)
let zombies () =
  let z = p ~zombie:true 21 20 "bash" in
  check "a zombie under the adapter" [ z ] z Not_running;
  let z' = p ~zombie:true 22 1 "sleep" in
  check "a zombie reparented to PID 1" [ z' ] z' Not_running

let resident () =
  let claude = p 21 20 "claude" and bridge = p 22 21 "agentd" in
  check "the adapter" [] adapter Resident;
  check "claude under the adapter" [ claude ] claude Resident;
  check "an MCP bridge under claude" [ claude; bridge ] bridge Resident

(* The tree claude_smoke.sh showed idle after a turn, the host gone
   (2026-11-28): podman-init, agentd, the adapter, claude, the MCP bridge.
   Nothing foreign. *)
let measured_claude () =
  let scan =
    [ p 1 0 "podman-init"; p 2 1 "agentd"; p 5 2 "claude_adapter"; p 10 5 "claude"; p 20 10 "agentd" ]
  in
  let r = { self = 2; clients = []; adapter = Some 5; helpers = [ "claude"; "agentd" ] } in
  Alcotest.(check (list cls))
    "the measured tree" [ Excluded; Excluded; Resident; Resident; Resident ]
    (List.map (class_of r scan) scan)

let foreign () =
  let claude = p 21 20 "claude" in
  let bash = p 23 21 "bash" and sleep = p 24 23 "sleep" in
  let scan = [ claude; bash; sleep ] in
  check "bash under claude" scan bash Foreign;
  check "sleep under that bash" scan sleep Foreign;
  (* R1: a sub-agent left running, once its shell is gone. *)
  let orphan = p 25 1 "claude" in
  check "claude reparented to PID 1" [ orphan ] orphan Foreign;
  let under_bash = p 26 23 "claude" in
  check "claude under a foreign bash" (scan @ [ under_bash ]) under_bash Foreign;
  (* A helper's name with a parent not read in the scan. *)
  let lost = p 27 99 "claude" in
  check "claude under a pid not read" [ lost ] lost Foreign;
  (* ACP terminals: agentd's children, not the adapter's. *)
  let term = p 28 10 "sh" in
  check "an ACP terminal under agentd" [ term ] term Foreign;
  (* R1 of the review: the adapter exited, its pid given to another
     process, which is not the adapter. *)
  let reused = p 20 1 "claude" and under = p 29 20 "claude" in
  Alcotest.check cls "the adapter's old pid, the adapter gone" Foreign
    (class_of { (roles ()) with adapter = None } [ init; agentd; reused; under ] reused);
  Alcotest.check cls "a helper under it" Foreign
    (class_of { (roles ()) with adapter = None } [ init; agentd; reused; under ] under)

(* R1, vibe: no python on its list; a test run hangs under a shell, and
   even a python straight under the adapter is foreign. Its worker is
   resident (6txvqfm5), under the adapter only, and what it starts is not. *)
let vibe () =
  let helpers = [ "vibe-background"; "agentd" ] and vibe_acp = p 20 10 "python3.14" in
  let roles' = { (roles ~helpers ()) with adapter = Some 20 } in
  let sh = p 21 20 "bash" and py = p 22 21 "python3" and direct = p 23 20 "python3" in
  let worker = p 24 20 "vibe-background" and git = p 25 24 "git" and under_sh = p 26 21 "vibe-background" in
  let scan = [ init; agentd; vibe_acp; sh; py; direct; worker; git; under_sh ] in
  Alcotest.check cls "vibe-acp, the adapter" Resident (class_of roles' scan vibe_acp);
  Alcotest.check cls "python under bash" Foreign (class_of roles' scan py);
  Alcotest.check cls "python under the adapter" Foreign (class_of roles' scan direct);
  Alcotest.check cls "Vibe's worker" Resident (class_of roles' scan worker);
  Alcotest.check cls "a git the worker runs" Foreign (class_of roles' scan git);
  Alcotest.check cls "its name under a shell" Foreign (class_of roles' scan under_sh)

(* R3: what could not be read counts. *)
let unreadable () =
  check "a pid gone or unreadable" [ Unreadable 50 ] (Unreadable 50) Foreign;
  check ~clients:[ 51 ] "the client, gone" [ Unreadable 51 ] (Unreadable 51) Excluded

(* Each pid one class: over a mixed scan, the four classes partition it. *)
let exclusive () =
  let scan =
    base
    @ [ p 21 20 "claude"; p 23 21 "bash"; p ~zombie:true 24 23 "sleep"; Unreadable 50; p 30 0 "timeout"; p 31 30 "agentd" ]
  in
  let r = roles ~clients:[ 31 ] () in
  let classes = List.map (class_of r scan) scan in
  Alcotest.(check int) "one class per pid" (List.length scan) (List.length classes);
  Alcotest.(check (list cls))
    "the classes"
    [ Excluded; Excluded; Resident; Resident; Foreign; Not_running; Foreign; Excluded; Excluded ]
    classes

(* The scan: listed twice; a new pid rescans; three unsettled scans give
   Unsettled; foreign entries are what it returns. *)
let scanning () =
  let procs = base @ [ p 21 20 "claude"; p 23 21 "bash" ] in
  let read pid = Option.value (List.find_opt (fun e -> pid_of e = pid) procs) ~default:(Unreadable pid) in
  let pids = List.map pid_of procs in
  (match scan (roles ()) ~list:(fun () -> pids) ~read with
  | Settled foreign -> Alcotest.(check (list int)) "settled: the bash" [ 23 ] (List.map pid_of foreign)
  | Unsettled -> Alcotest.fail "unsettled");
  (* A child appears once, after the first listing: the rescan sees it. *)
  let calls = ref 0 in
  let list () =
    incr calls;
    if !calls >= 2 then pids @ [ 60 ] else pids
  in
  let read' pid = if pid = 60 then p 60 1 "sleep" else read pid in
  (match scan (roles ()) ~list ~read:read' with
  | Settled foreign -> Alcotest.(check (list int)) "rescanned: the new child counts" [ 23; 60 ] (List.map pid_of foreign)
  | Unsettled -> Alcotest.fail "unsettled after one change");
  Alcotest.(check int) "listed four times (two scans)" 4 !calls;
  (* New pids every time. *)
  let n = ref 100 in
  let list () = incr n; pids @ [ !n ] in
  (match scan (roles ()) ~list ~read:(fun pid -> if pid > 100 then p pid 1 "x" else read pid) with
  | Unsettled -> ()
  | Settled _ -> Alcotest.fail "should not settle");
  (* A pid gone between listing and reading counts. *)
  match scan (roles ()) ~list:(fun () -> pids @ [ 70 ]) ~read with
  | Settled foreign -> Alcotest.(check (list int)) "a gone pid counts" [ 23; 70 ] (List.map pid_of foreign)
  | Unsettled -> Alcotest.fail "unsettled"

let parsing () =
  Alcotest.(check (option (triple int char string)))
    "stat" (Some (1, 'S', "claude")) (parse_stat "20 (claude) S 1 20 20 0 -1 4194560 …");
  Alcotest.(check (option (triple int char string)))
    "stat, a comm with ') ('" (Some (7, 'Z', "a) (b")) (parse_stat "9 (a) (b) Z 7 9 9");
  Alcotest.(check (option (triple int char string))) "stat, garbage" None (parse_stat "nonsense");
  Alcotest.(check string) "cmdline" "claude" (name_of_cmdline ~cmdline:"/opt/agent/bin/claude\000--print\000" ~comm:"node");
  Alcotest.(check string) "empty cmdline" "kworker" (name_of_cmdline ~cmdline:"" ~comm:"kworker")

let () =
  Alcotest.run "busy"
    [
      ( "classes",
        [
          Alcotest.test_case "the container's machinery" `Quick machinery;
          Alcotest.test_case "the read's own processes (R2)" `Quick the_read;
          Alcotest.test_case "zombies are not running (R4)" `Quick zombies;
          Alcotest.test_case "resident" `Quick resident;
          Alcotest.test_case "claude, as measured idle" `Quick measured_claude;
          Alcotest.test_case "foreign, by place in the tree (R1)" `Quick foreign;
          Alcotest.test_case "vibe (R1)" `Quick vibe;
          Alcotest.test_case "unreadable counts (R3)" `Quick unreadable;
          Alcotest.test_case "one class per pid" `Quick exclusive;
        ] );
      ("scan", [ Alcotest.test_case "listed twice, rescanned (R3)" `Quick scanning ]);
      ("proc", [ Alcotest.test_case "stat and cmdline" `Quick parsing ]);
    ]
