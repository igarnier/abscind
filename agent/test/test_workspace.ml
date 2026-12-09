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
      | Signaled n -> Format.fprintf ppf "Signaled %d" n
      | Unknown -> Format.fprintf ppf "Unknown")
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

(* pt6w50dr: running_terminals counts the terminals still running: not
   one that exited, nor one released while it ran (killed with it). *)
let running_count () =
  with_workspace @@ fun ~base:_ ws ->
  let start args =
    match Workspace.create_terminal ws ~command:"sh" ~args ~env:[] ~cwd:None ~output_byte_limit:None with
    | Ok id -> id
    | Error e -> Alcotest.fail (Workspace.error_message e)
  in
  Alcotest.(check int) "none" 0 (Workspace.running_terminals ws);
  let long = start [ "-c"; "sleep 30" ] and other = start [ "-c"; "sleep 30" ] in
  let short = start [ "-c"; "exit 0" ] in
  ignore (Workspace.wait_for_exit ws ~terminal_id:short);
  Alcotest.(check int) "two running, one exited" 2 (Workspace.running_terminals ws);
  ignore (Workspace.release ws ~terminal_id:other);
  Alcotest.(check int) "one released" 1 (Workspace.running_terminals ws);
  ignore (Workspace.kill ws ~terminal_id:long);
  ignore (Workspace.wait_for_exit ws ~terminal_id:long);
  Alcotest.(check int) "the last killed" 0 (Workspace.running_terminals ws);
  List.iter (fun terminal_id -> ignore (Workspace.release ws ~terminal_id)) [ long; short ]

(* afwc4k9b: a terminal whose exit cannot be awaited. Every waiter, one
   waiting already and one coming later, gets Terminal_failed, within a
   deadline (on main they waited forever); a client polling output sees an
   exit, Unknown; and the process, whose state is no longer known, is
   killed. *)
let failed_await () =
  let base = Filename.temp_dir "ws-test" "" in
  let root = Filename.concat base "root" in
  Unix.mkdir root 0o755;
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  (* Fails after the real exit, or before it (0.3 s on, without awaiting). *)
  let before_exit = ref false in
  let await p =
    if !before_exit then Eio.Time.sleep clock 0.3 else ignore (Eio.Process.await p);
    failwith "no status"
  in
  let ws =
    Workspace.For_tests.create ~await ~read:Eio.Flow.single_read ~sw ~fs:(Eio.Stdenv.fs env)
      ~mgr:(Eio.Stdenv.process_mgr env) ~root ~output_limit:4096 ()
  in
  let start args =
    match Workspace.create_terminal ws ~command:"sh" ~args ~env:[] ~cwd:None ~output_byte_limit:None with
    | Ok id -> id
    | Error e -> Alcotest.fail (Workspace.error_message e)
  in
  let failed id = Error (Workspace.Terminal_failed { id; message = "Failure(\"no status\")" }) in
  let within what f =
    match Eio.Time.with_timeout_exn clock 5.0 f with
    | r -> r
    | exception Eio.Time.Timeout -> Alcotest.failf "%s: no answer within 5 s" what
  in
  (* 1. After the process's own end: a waiter already waiting, then one
     coming later, then output. *)
  let id = start [ "-c"; "sleep 0.3; echo done" ] in
  let pending, pending_r = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () -> Eio.Promise.resolve pending_r (Workspace.wait_for_exit ws ~terminal_id:id));
  Alcotest.(check (result exit_status error)) "a waiter waiting already" (failed id)
    (within "the waiter waiting already" (fun () -> Eio.Promise.await pending));
  Alcotest.(check (result exit_status error)) "a waiter coming later" (failed id)
    (within "the later waiter" (fun () -> Workspace.wait_for_exit ws ~terminal_id:id));
  (match Workspace.output ws ~terminal_id:id with
  | Ok (_, _, exit) -> Alcotest.(check (option exit_status)) "output's exit, polled" (Some Unknown) exit
  | Error e -> Alcotest.fail (Workspace.error_message e));
  (* 2. Before it: the process is killed (a zombie or gone, not running). *)
  before_exit := true;
  let pidfile = Filename.concat base "pid" in
  let id = start [ "-c"; Printf.sprintf "echo $$ > %s; exec sleep 30" (Filename.quote pidfile) ] in
  let rec pid n =
    let line = try In_channel.with_open_text pidfile In_channel.input_line with Sys_error _ -> None in
    match line with
    | Some l when String.trim l <> "" -> int_of_string (String.trim l)
    | _ when n > 0 ->
        Eio.Time.sleep clock 0.05;
        pid (n - 1)
    | _ -> Alcotest.fail "no pid"
  in
  let pid = pid 100 in
  Alcotest.(check (result exit_status error)) "failed at once" (failed id)
    (within "the waiter" (fun () -> Workspace.wait_for_exit ws ~terminal_id:id));
  let running () =
    match In_channel.with_open_text (Printf.sprintf "/proc/%d/stat" pid) In_channel.input_all with
    | stat -> (
        (* "pid (comm) S ...": the state after the last ')'. *)
        match String.rindex_opt stat ')' with Some i -> stat.[i + 2] <> 'Z' | None -> true)
    | exception Sys_error _ -> false
  in
  let rec ended n = (not (running ())) || (n > 0 && (Eio.Time.sleep clock 0.05; ended (n - 1))) in
  Alcotest.(check bool) "the process, killed" true (ended 100)

(* rg8pgbe3: a terminal whose output reading fails. Each stream's read
   fails on its second call, its first having returned something. *)
let failed_read () =
  let base = Filename.temp_dir "ws-test" "" in
  let root = Filename.concat base "root" in
  Unix.mkdir root 0o755;
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let reads = ref [] in
  let read source buf =
    let n = Option.value (List.assq_opt source !reads) ~default:0 in
    reads := (source, n + 1) :: List.remove_assq source !reads;
    if n >= 1 then failwith "a test's read failure"
    else Eio.Flow.single_read source buf
  in
  let ws =
    Workspace.For_tests.create ~await:Eio.Process.await ~read ~sw ~fs:(Eio.Stdenv.fs env)
      ~mgr:(Eio.Stdenv.process_mgr env) ~root ~output_limit:4096 ()
  in
  let start script =
    match Workspace.create_terminal ws ~command:"sh" ~args:[ "-c"; script ] ~env:[] ~cwd:None ~output_byte_limit:None with
    | Ok id -> id
    | Error e -> Alcotest.fail (Workspace.error_message e)
  in
  let wait id =
    match Eio.Time.with_timeout_exn clock 10.0 (fun () -> Workspace.wait_for_exit ws ~terminal_id:id) with
    | Ok exit -> exit
    | Error e -> Alcotest.fail (Workspace.error_message e)
    | exception Eio.Time.Timeout -> Alcotest.fail "wait_for_exit: no answer within 10 s"
  in
  let output id =
    match Workspace.output ws ~terminal_id:id with
    | Ok (text, truncated, _) -> (text, truncated)
    | Error e -> Alcotest.fail (Workspace.error_message e)
  in
  let contains s sub =
    let n = String.length sub in
    let rec at i = i + n <= String.length s && (String.sub s i n = sub || at (i + 1)) in
    at 0
  in
  let marker stream = "\n[agentd: reading the terminal's " ^ stream ^ " failed (" in
  (* 1. stdout fails on its second read: the first chunk kept, the marker
     at the end, truncated, the exit still reported (whatever it is: the
     second printf meets a closed pipe). *)
  let id = start "exec 2>/dev/null; printf first; sleep 0.2; printf second" in
  Alcotest.(check bool) "the exit, still reported" true (wait id <> Unknown);
  let text, truncated = output id in
  Alcotest.(check bool) "truncated" true truncated;
  Alcotest.(check bool) ("the first chunk: " ^ text) true (String.starts_with ~prefix:"first" text);
  Alcotest.(check bool) ("not the second: " ^ text) false (contains text "second");
  Alcotest.(check bool) ("stdout's marker, at the end: " ^ text) true
    (contains text (marker "stdout") && String.ends_with ~suffix:"; what followed is missing]\n" text);
  Alcotest.(check bool) ("no stderr marker: " ^ text) false (contains text (marker "stderr"));
  (* 2. The child goes on writing, past a pipe's capacity, after the
     failed read: it still ends, since its pipe was closed (EPIPE here:
     children of an Eio program inherit SIGPIPE ignored; SIGPIPE
     otherwise). Unclosed, it would block on the full pipe, and [wait]
     would time out. *)
  let id = start "exec 2>/dev/null; printf first; sleep 0.2; head -c 1000000 /dev/zero; echo after" in
  Alcotest.(check bool) "writing on past a pipe's capacity: ended" true (wait id <> Unknown);
  (* 3. Both streams fail: each is named. *)
  let id = start "printf a; printf b >&2; sleep 0.2; printf c; printf d >&2" in
  ignore (wait id);
  let text, truncated = output id in
  Alcotest.(check bool) "both: truncated" true truncated;
  Alcotest.(check bool) ("both: stdout's marker: " ^ text) true (contains text (marker "stdout"));
  Alcotest.(check bool) ("both: stderr's marker: " ^ text) true (contains text (marker "stderr"))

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
  (* An answer longer than a pipe holds (yd4ybfwk): 1 MiB. *)
  let big = String.make (1024 * 1024) 'z' in
  ok (Workspace.write_text_file ws ~path:(Filename.concat root "big") ~content:big);
  Alcotest.(check int) "a long answer" (String.length big)
    (String.length (ok (Workspace.read_text_file ws ~path:(Filename.concat root "big") ~line:None ~limit:None)));
  ignore (Sys.command ("rm -rf " ^ Filename.quote root))

(* Workspace.json_length is Yojson's length for every byte, and a UTF-8
   text. *)
let test_json_length () =
  let yojson s = String.length (Yojson.Safe.to_string (`String s)) - 2 in
  for b = 0 to 255 do
    let s = String.make 1 (Char.chr b) in
    Alcotest.(check int) (Printf.sprintf "byte %d" b) (yojson s) (Workspace.json_length s)
  done;
  let text = "caf\xc3\xa9 \"quoted\"\n\ttab \\ \x01\x7f" in
  Alcotest.(check int) "a text" (yojson text) (Workspace.json_length text)

(* A read answers at most Workspace.read_limit bytes once JSON-encoded
   (hzw42jb4), so that its whole line fits the 8 MiB our adapters read:
   more is Too_large, which a read in parts avoids; the same through the
   helper. The content escapes: 4 bytes, 11 encoded. *)
let test_read_limit () =
  let agentd = Filename.concat (Filename.dirname Sys.executable_name) "../apps/agentd/agentd.exe" in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let root = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "ws-limit-%d" (Unix.getpid ())) in
  Unix.mkdir root 0o755;
  let unit = "a\"\n\x01" in
  let units = Workspace.read_limit / 11 in
  let at = String.concat "" (List.init units (fun _ -> unit)) ^ String.make (Workspace.read_limit - (11 * units)) 'a' in
  Alcotest.(check int) "the content's encoding, at the limit" Workspace.read_limit (Workspace.json_length at);
  let line =
    Yojson.Safe.to_string
      (`Assoc [ ("jsonrpc", `String "2.0"); ("id", `Int 1_000_000); ("result", `Assoc [ ("content", `String at) ]) ])
    ^ "\n"
  in
  Alcotest.(check bool) "its whole line fits 8 MiB" true (String.length line <= 8 * 1024 * 1024);
  Out_channel.with_open_bin (Filename.concat root "at") (fun oc -> output_string oc at);
  Out_channel.with_open_bin (Filename.concat root "over") (fun oc -> output_string oc (at ^ "a"));
  Out_channel.with_open_bin (Filename.concat root "large") (fun oc -> output_string oc (String.make (Workspace.read_limit + 1) 'a'));
  let make fs_helper =
    Workspace.create ?fs_helper ~sw ~fs:(Eio.Stdenv.fs env) ~mgr:(Eio.Stdenv.process_mgr env) ~root ~output_limit:4096 ()
  in
  List.iter
    (fun (how, ws) ->
      let read path ~line ~limit = Workspace.read_text_file ws ~path:(Filename.concat root path) ~line ~limit in
      Alcotest.(check bool) (how ^ ": at the limit") true (read "at" ~line:None ~limit:None = Ok at);
      List.iter
        (fun name ->
          match read name ~line:None ~limit:None with
          | Error (Workspace.Too_large p) -> Alcotest.(check string) (how ^ ": its path") (Filename.concat root name) p
          | _ -> Alcotest.fail (how ^ ": " ^ name ^ ", answered"))
        [ "over"; "large" ];
      Alcotest.(check bool) (how ^ ": in parts") true (read "over" ~line:(Some 2) ~limit:(Some 1) = Ok "\x01a\""))
    [ ("here", make None); ("helper", make (Some [ agentd; "fs" ])) ];
  (* A helper that writes more than any answer, on stdout or stderr: the
     agent's processes may have taken it over. *)
  List.iter
    (fun (stream, script) ->
      let ws = make (Some [ "sh"; "-c"; script ]) in
      match Workspace.read_text_file ws ~path:(Filename.concat root "at") ~line:None ~limit:None with
      | Error (Workspace.Io_error { message = "the file helper failed"; _ }) -> ()
      | _ -> Alcotest.fail ("a helper writing too much on " ^ stream))
    [
      ("stdout", Printf.sprintf "head -c %d /dev/zero | tr '\\0' a" (Workspace.read_limit + (128 * 1024)));
      ("stderr", "head -c 200000 /dev/zero | tr '\\0' a >&2; echo '{\"ok\": \"x\"}'");
    ];
  ignore (Sys.command ("rm -rf " ^ Filename.quote root))

(* A workspace whose terminals run as a user (here our own) signals them
   with the function given with it, which agentd needs since it may not
   signal the agent's processes itself (gsjee8gp); and only while they run.
   [close_all ~clock] waits for those it killed. *)
let test_run_as_signal () =
  let root = Filename.temp_dir "ws-signal" "" in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let me = Unix.getpwuid (Unix.getuid ()) in
  let run_as = { Workspace.uid = me.pw_uid; gid = Unix.getgid (); user = me.pw_name; home = me.pw_dir } in
  let sent = ref [] in
  let signal pid number =
    sent := (pid, number) :: !sent;
    Unix.kill pid number;
    `Sent
  in
  let ws =
    Workspace.create ~agent:{ run_as; signal; enter_cgroup = None } ~sw ~fs:(Eio.Stdenv.fs env) ~mgr:(Eio.Stdenv.process_mgr env) ~root
      ~output_limit:4096 ()
  in
  let start () =
    match Workspace.create_terminal ws ~command:"sleep" ~args:[ "30" ] ~env:[] ~cwd:None ~output_byte_limit:None with
    | Ok id -> id
    | Error e -> Alcotest.fail (Workspace.error_message e)
  in
  let killed = start () in
  ignore (Workspace.kill ws ~terminal_id:killed);
  Alcotest.(check (result exit_status error)) "killed through it"
    (Ok (Signaled Sys.sigkill)) (Workspace.wait_for_exit ws ~terminal_id:killed);
  Alcotest.(check (list int)) "one SIGKILL" [ Sys.sigkill ] (List.map snd !sent);
  ignore (Workspace.kill ws ~terminal_id:killed);
  Alcotest.(check int) "not again once it has exited" 1 (List.length !sent);
  let running = start () in
  ignore running;
  let t0 = Unix.gettimeofday () in
  Workspace.close_all ~clock:(Eio.Stdenv.clock env) ws;
  Alcotest.(check int) "close_all kills through it" 2 (List.length !sent);
  Alcotest.(check bool) "and is done once it has exited" true (Unix.gettimeofday () -. t0 < 2.0);
  ignore (Sys.command ("rm -rf " ^ Filename.quote root))

(* ynjf6zhy: a terminal given a cgroup starts through the agent's
   [enter_cgroup] wrapper, its user always [run_as]'s, the command looked
   up first (Command_not_found as before); without such an agent, a
   cgroup is [Invalid_argument]. A kill the wrapper's root window refuses
   (EPERM) is tried again; one outside a wrapper is not. Here the wrapper
   is a script that records its arguments and executes what follows "--",
   as our own user. *)
let test_terminal_cgroup () =
  let root = Filename.temp_dir "ws-cgroup" "" in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let me = Unix.getpwuid (Unix.getuid ()) in
  let run_as = { Workspace.uid = me.pw_uid; gid = Unix.getgid (); user = me.pw_name; home = me.pw_dir } in
  let record = Filename.concat root ".record" in
  let wrapper = Filename.concat root ".wrapper" in
  Out_channel.with_open_bin wrapper (fun oc ->
      Printf.fprintf oc "#!/bin/sh\nprintf '%%s\\n' \"$@\" > %s\nwhile [ \"$1\" != -- ]; do shift; done\nshift\nexec \"$@\"\n"
        (Filename.quote record));
  Unix.chmod wrapper 0o755;
  let refusals = ref 1 and sent = ref [] in
  let signal pid number =
    sent := pid :: !sent;
    if !refusals > 0 then (
      decr refusals;
      `Not_permitted)
    else (
      Unix.kill pid number;
      `Sent)
  in
  let make agent = Workspace.create ?agent ~sw ~fs:(Eio.Stdenv.fs env) ~mgr:(Eio.Stdenv.process_mgr env) ~root ~output_limit:4096 () in
  let dir = "/sys/fs/cgroup/agent/adapter-7" in
  let start ?cgroup ws command args =
    Workspace.create_terminal ?cgroup ws ~command ~args ~env:[] ~cwd:None ~output_byte_limit:None
  in
  List.iter
    (fun (what, agent) ->
      match start ~cgroup:dir (make agent) "true" [] with
      | exception Invalid_argument _ -> ()
      | _ -> Alcotest.fail ("a cgroup accepted " ^ what))
    [ ("without an agent", None); ("without a wrapper", Some { Workspace.run_as; signal; enter_cgroup = None }) ];
  let ws = make (Some { Workspace.run_as; signal; enter_cgroup = Some wrapper }) in
  let id = match start ~cgroup:dir ws "echo" [ "hi" ] with Ok id -> id | Error e -> Alcotest.fail (Workspace.error_message e) in
  Alcotest.(check (result exit_status error)) "through the wrapper" (Ok (Exited 0)) (Workspace.wait_for_exit ws ~terminal_id:id);
  (match Workspace.output ws ~terminal_id:id with
  | Ok (text, _, _) -> Alcotest.(check string) "the command's output" "hi\n" text
  | Error e -> Alcotest.fail (Workspace.error_message e));
  let lines = String.split_on_char '\n' (String.trim (In_channel.with_open_bin record In_channel.input_all)) in
  (match lines with
  | [ "enter-cgroup"; "--existing"; "--agent-user"; user; d; "--"; exe; "hi" ] ->
      Alcotest.(check string) "the user: run_as's" me.pw_name user;
      Alcotest.(check string) "the cgroup" dir d;
      Alcotest.(check bool) ("the command, looked up: " ^ exe) true
        (Filename.is_relative exe = false && Filename.basename exe = "echo")
  | _ -> Alcotest.fail ("the wrapper's arguments: " ^ String.concat " " lines));
  Alcotest.(check bool) "a missing command: Command_not_found" true
    (start ~cgroup:dir ws "no-such-command-xyz" [] = Error (Command_not_found "no-such-command-xyz"));
  (* Refused once, as in the wrapper's root window: tried again. *)
  let id = match start ~cgroup:dir ws "sleep" [ "30" ] with Ok id -> id | Error e -> Alcotest.fail (Workspace.error_message e) in
  ignore (Workspace.kill ws ~terminal_id:id);
  Alcotest.(check (result exit_status error)) "killed on the second try" (Ok (Signaled Sys.sigkill))
    (Workspace.wait_for_exit ws ~terminal_id:id);
  Alcotest.(check int) "two tries" 2 (List.length !sent);
  (* Outside a wrapper, EPERM is not tried again. *)
  sent := [];
  refusals := 1;
  let id = match start ws "sleep" [ "30" ] with Ok id -> id | Error e -> Alcotest.fail (Workspace.error_message e) in
  ignore (Workspace.kill ws ~terminal_id:id);
  Alcotest.(check int) "one try" 1 (List.length !sent);
  Workspace.close_all ~clock:(Eio.Stdenv.clock env) ws;
  ignore (Sys.command ("rm -rf " ^ Filename.quote root))

(* A file helper still running when its read fails is killed through the
   workspace's signaller, as the agent's processes must be (gsjee8gp);
   one that answers is not signalled. Here run_as is our own user. *)
let test_helper_killed () =
  let root = Filename.temp_dir "ws-helper-kill" "" in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let me = Unix.getpwuid (Unix.getuid ()) in
  let run_as = { Workspace.uid = me.pw_uid; gid = Unix.getgid (); user = me.pw_name; home = me.pw_dir } in
  let sent = ref [] in
  let signal pid number =
    sent := (pid, number) :: !sent;
    Unix.kill pid number;
    `Sent
  in
  let make script =
    Workspace.create ~agent:{ run_as; signal; enter_cgroup = None } ~fs_helper:[ "sh"; "-c"; script ] ~sw ~fs:(Eio.Stdenv.fs env)
      ~mgr:(Eio.Stdenv.process_mgr env) ~root ~output_limit:4096 ()
  in
  let read ws = Workspace.read_text_file ws ~path:(Filename.concat root "f") ~line:None ~limit:None in
  Alcotest.(check bool) "an answer" true (read (make "echo '{\"ok\": \"x\"}'") = Ok "x");
  Alcotest.(check int) "not signalled" 0 (List.length !sent);
  (* Too much on stderr, then it would stay. *)
  (match read (make "head -c 200000 /dev/zero >&2; exec sleep 300") with
  | Error (Workspace.Io_error _) -> ()
  | _ -> Alcotest.fail "a failed helper's read");
  (match !sent with
  | [ (pid, number) ] ->
      Alcotest.(check int) "SIGKILL" Sys.sigkill number;
      let rec gone n =
        match Unix.kill pid 0 with
        | () -> if n = 0 then false else (Eio.Time.sleep (Eio.Stdenv.clock env) 0.05; gone (n - 1))
        | exception Unix.Unix_error (Unix.ESRCH, _, _) -> true
      in
      Alcotest.(check bool) "and gone (reaped)" true (gone 40)
  | l -> Alcotest.failf "%d signals" (List.length l));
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
          Alcotest.test_case "running terminals counted" `Quick running_count;
          Alcotest.test_case "an exit that cannot be awaited" `Quick failed_await;
          Alcotest.test_case "output whose reading fails" `Quick failed_read;
          Alcotest.test_case "fs through the helper" `Quick test_fs_helper;
          Alcotest.test_case "terminals signalled as their user" `Quick test_run_as_signal;
          Alcotest.test_case "a failed helper killed as its user" `Quick test_helper_killed;
          Alcotest.test_case "a terminal in a cgroup, through the wrapper" `Quick test_terminal_cgroup;
          Alcotest.test_case "JSON's length" `Quick test_json_length;
          Alcotest.test_case "reads up to the limit" `Quick test_read_limit;
        ] );
    ]
