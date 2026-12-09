(* agentd relay with the mock adapter, end to end and without a container:
   a host attaches through [agentd attach] (as the control plane does,
   through podman exec), drives a session, detaches in the middle of a turn
   and attaches again, losing nothing. *)

let executable name =
  Filename.concat (Filename.dirname Sys.executable_name) ("../apps/" ^ name ^ "/" ^ name ^ ".exe")

let j = Yojson.Safe.from_string
let s = Yojson.Safe.to_string
(* A field, or `Null if any step is missing. *)
let member k = function `Assoc l -> Option.value (List.assoc_opt k l) ~default:`Null | _ -> `Null

let rec mkdir_p d =
  if not (Sys.file_exists d) then (
    mkdir_p (Filename.dirname d);
    Unix.mkdir d 0o700)

let token = "relay-test-token-0123456789"

type host = { send : string -> unit; next : unit -> Yojson.Safe.t option; close : unit -> unit }

let test_relay () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  (* Short paths: a Unix socket's path is limited to about 100 bytes. *)
  let dir = Printf.sprintf "/tmp/agentd-relay-%d" (Unix.getpid ()) in
  mkdir_p (dir ^ "/workspace");
  Out_channel.with_open_bin (dir ^ "/workspace/README.md") (fun oc -> output_string oc "hello readme");
  Out_channel.with_open_bin (dir ^ "/token") (fun oc -> output_string oc token);
  Unix.chmod (dir ^ "/token") 0o600;
  let socket = dir ^ "/s/attach.sock" in
  let out_r, out_w = Eio.Process.pipe ~sw mgr in
  let agentd =
    Eio.Process.spawn ~sw mgr ~stdout:out_w
      ~stderr:(Eio.Stdenv.stderr env)
      [
        executable "agentd"; "relay"; "--adapter-cmd"; executable "mock_adapter";
        "--workspace"; dir ^ "/workspace"; "--token-file"; dir ^ "/token";
        "--socket"; socket; "--mcp-socket"; dir ^ "/m/mcp.sock"; "--linger"; "1";
      ]
  in
  Eio.Flow.close out_w;
  let ready = Eio.Buf_read.(of_flow ~max_size:4096 out_r |> line) in
  Alcotest.(check bool) "ready line" true (String.starts_with ~prefix:"AGENTD_READY" ready);
  Alcotest.(check int) "socket mode" 0o600 (Unix.stat socket).Unix.st_perm;
  (* A host, through [agentd attach]. *)
  let attach ~epoch ?after ?channel () =
    let in_r, in_w = Eio.Process.pipe ~sw mgr in
    let o_r, o_w = Eio.Process.pipe ~sw mgr in
    let proc =
      Eio.Process.spawn ~sw mgr ~stdin:in_r ~stdout:o_w
        [ executable "agentd"; "attach"; "--socket"; socket ]
    in
    Eio.Flow.close in_r;
    Eio.Flow.close o_w;
    let reader = Eio.Buf_read.of_flow ~max_size:(1 lsl 24) o_r in
    let send line = Eio.Flow.copy_string (line ^ "\n") in_w in
    send
      (s
         (`Assoc
           [
             ( "attach",
               `Assoc
                 ([ ("token", `String token); ("epoch", `Int epoch) ]
                 @ (match after with Some a -> [ ("after", `Int a) ] | None -> [])
                 @ match channel with Some c -> [ ("channel", `String c) ] | None -> []) );
           ]));
    (* Acks come when they are due ({"ack": n}, eczscha9): skipped. *)
    let rec next () =
      match Eio.Time.with_timeout_exn clock 10.0 (fun () -> Eio.Buf_read.line reader) with
      | l when member "ack" (j l) <> `Null -> next ()
      | l -> Some (j l)
      | exception (End_of_file | Eio.Io _) -> None
    in
    let close () =
      (try Eio.Flow.close in_w with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
      ignore (Eio.Process.await proc)
    in
    { send; next; close }
  in
  let host_seq = ref 0 in
  let request h id meth params =
    incr host_seq;
    h.send
      (s
         (`Assoc
           [
             ("seq", `Int !host_seq);
             ( "msg",
               `Assoc
                 [ ("jsonrpc", `String "2.0"); ("id", `String id); ("method", `String meth); ("params", params) ]
             );
           ]))
  in
  let respond h id result =
    incr host_seq;
    h.send
      (s
         (`Assoc
           [
             ("seq", `Int !host_seq);
             ("msg", `Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ]);
           ]))
  in
  let seen = ref [] (* every message from the agent, in order *) and last_seq = ref 0 in
  (* Read frames until [stop msg] holds, recording each message once. *)
  let rec until h stop =
    match h.next () with
    | None -> Alcotest.fail "the attach connection ended"
    | Some f -> (
        match (member "seq" f, member "msg" f) with
        | `Int n, msg ->
            if n > !last_seq then (
              last_seq := n;
              seen := msg :: !seen);
            if stop msg then msg else until h stop
        | _ -> until h stop)
  in
  let method_is m msg = member "method" msg = `String m in
  let response_to id msg = member "id" msg = `String id && member "method" msg = `Null in
  (* 1. Attach, initialize, a session. *)
  let h = attach ~epoch:1 () in
  let hello = Option.get (h.next ()) in
  let channel = (match hello |> member "hello" |> member "channel" with `String c -> c | _ -> Alcotest.fail "no channel") in
  Alcotest.(check string) "hello" "0" (s (hello |> member "hello" |> member "lastHostSeq"));
  request h "1:1" "initialize"
    (`Assoc [ ("protocolVersion", `Int 1); ("clientCapabilities", `Assoc []) ]);
  ignore (until h (response_to "1:1"));
  request h "1:2" "session/new" (`Assoc [ ("cwd", `String (dir ^ "/workspace")); ("mcpServers", `List []) ]);
  let session_id =
    (match until h (response_to "1:2") |> member "result" |> member "sessionId" with `String i -> i | _ -> Alcotest.fail "no session")
  in
  (* 2. A turn that reads a file, runs a terminal, streams, then asks for
     permission. *)
  request h "1:3" "session/prompt"
    (`Assoc
      [
        ("sessionId", `String session_id);
        ("prompt", `List [ `Assoc [ ("type", `String "text"); ("text", `String "read terminal slow") ] ]);
      ]);
  let permission = until h (method_is "session/request_permission") in
  let processed = !last_seq in
  (* The status query: a turn is in progress (blocked on permission). *)
  let status () =
    Eio.Switch.run @@ fun ssw ->
    let flow = Eio.Net.connect ~sw:ssw (Eio.Stdenv.net env) (`Unix socket) in
    Eio.Flow.copy_string (s (`Assoc [ ("status", `Assoc [ ("token", `String token) ]) ]) ^ "\n") flow;
    j Eio.Buf_read.(of_flow ~max_size:4096 flow |> line) |> member "status"
  in
  (* With the unanswered prompts, the channel and the last seq (wsc4z3wx). *)
  let check_status what turn prompts =
    let st = status () in
    let is k v = Alcotest.(check string) (what ^ ": " ^ k) (s v) (s (member k st)) in
    is "turnInProgress" (`Bool turn);
    is "prompts" (`List prompts);
    is "channel" (`String channel);
    is "lastSeq" (`Int !last_seq)
  in
  check_status "status, a turn in progress" true [ `String "1:3" ];
  (* 3. Detach in the middle of the turn, then a lower epoch is refused. *)
  h.close ();
  let stale = attach ~epoch:0 () in
  (match stale.next () with
  | Some e -> Alcotest.(check string) "a lower epoch: 409" "409" (s (e |> member "error" |> member "status"))
  | None -> Alcotest.fail "no answer to a stale attach");
  stale.close ();
  (* 4. Reattach (same epoch): the hello says where the host was, and the
     unanswered permission request comes again, with the same id. *)
  let h = attach ~epoch:1 ~after:processed ~channel () in
  let hello = Option.get (h.next ()) in
  Alcotest.(check string) "lastHostSeq after reattaching" "3"
    (s (hello |> member "hello" |> member "lastHostSeq"));
  let again = Option.get (h.next ()) in
  Alcotest.(check string) "the request again, same id"
    (s (member "id" permission)) (s (member "id" (member "msg" again)));
  respond h (member "id" permission)
    (`Assoc [ ("outcome", `Assoc [ ("outcome", `String "selected"); ("optionId", `String "allow") ]) ]);
  let done_ = until h (response_to "1:3") in
  Alcotest.(check string) "the turn ends" {|"end_turn"|}
    (s (done_ |> member "result" |> member "stopReason"));
  check_status "status, no turn" false [];
  (* What the host saw: file and terminal served inside, never sent out;
     every message once, in order. *)
  let text =
    String.concat ""
      (List.rev_map
         (fun m ->
           match m |> member "params" |> member "update" |> member "content" |> member "text" with
           | `String t -> t
           | _ -> "")
         !seen)
  in
  let contains needle =
    let ln = String.length needle and lh = String.length text in
    let rec at i = i + ln <= lh && (String.sub text i ln = needle || at (i + 1)) in
    at 0
  in
  Alcotest.(check bool) "the file was read inside" true (contains "README.md says:\nhello readme");
  Alcotest.(check bool) "the terminal ran inside" true (contains "hello from terminal");
  Alcotest.(check bool) "streamed to the end" true (contains "working... 5/5" && contains "Tests passed");
  Alcotest.(check bool) "no fs/terminal request reached the host" false
    (List.exists
       (fun m ->
         match member "method" m with
         | `String meth -> String.starts_with ~prefix:"fs/" meth || String.starts_with ~prefix:"terminal/" meth
         | _ -> false)
       !seen);
  (* 5. A new epoch with a full replay: every frame since the start. *)
  h.close ();
  let h = attach ~epoch:2 () in
  let hello = Option.get (h.next ()) in
  Alcotest.(check string) "a new epoch starts at 0" "0"
    (s (hello |> member "hello" |> member "lastHostSeq"));
  let rec count n = if n = !last_seq then n else match h.next () with Some _ -> count (n + 1) | None -> n in
  Alcotest.(check int) "a full replay" !last_seq (count 0);
  h.close ();
  (* 6. Stop: SIGTERM, and agentd exits. *)
  Eio.Process.signal agentd Sys.sigterm;
  ignore (Eio.Process.await agentd);
  Alcotest.(check bool) "the socket is removed" false (Sys.file_exists socket);
  ignore (Sys.command ("rm -rf " ^ Filename.quote dir))

(* The agent exits: pending requests fail, the channel ends with its
   status, and agentd exits with it once a host has been told. *)
let test_agent_exit () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let mgr = Eio.Stdenv.process_mgr env in
  let dir = Printf.sprintf "/tmp/agentd-exit-%d" (Unix.getpid ()) in
  mkdir_p (dir ^ "/workspace");
  Out_channel.with_open_bin (dir ^ "/token") (fun oc -> output_string oc token);
  Unix.chmod (dir ^ "/token") 0o600;
  (* An "agent" that exits with 7 as soon as it reads anything. *)
  let agent = dir ^ "/agent.sh" in
  Out_channel.with_open_bin agent (fun oc -> output_string oc "#!/bin/sh\nread line\nexit 7\n");
  Unix.chmod agent 0o700;
  let socket = dir ^ "/attach.sock" in
  let out_r, out_w = Eio.Process.pipe ~sw mgr in
  let agentd =
    Eio.Process.spawn ~sw mgr ~stdout:out_w
      [
        executable "agentd"; "relay"; "--adapter-cmd"; agent; "--workspace"; dir ^ "/workspace";
        "--token-file"; dir ^ "/token"; "--socket"; socket; "--mcp-socket"; dir ^ "/m/mcp.sock"; "--linger"; "30";
      ]
  in
  Eio.Flow.close out_w;
  ignore Eio.Buf_read.(of_flow ~max_size:4096 out_r |> line);
  let flow = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Unix socket) in
  let r = Eio.Buf_read.of_flow ~max_size:(1 lsl 20) flow in
  Eio.Flow.copy_string
    (Printf.sprintf {|{"attach":{"token":"%s","epoch":1}}|} token ^ "\n"
    ^ {|{"seq":1,"msg":{"jsonrpc":"2.0","id":"1:1","method":"initialize","params":{}}}|} ^ "\n")
    flow;
  let lines = ref [] in
  (try
     while true do
       lines := j (Eio.Buf_read.line r) :: !lines
     done
   with End_of_file | Eio.Io _ -> ());
  (* An ack, if the agent took more than a second to exit. *)
  (match List.filter (fun f -> member "ack" f = `Null) (List.rev !lines) with
  | [ _hello; failed; exit ] ->
      Alcotest.(check string) "the request fails" {|"the agent exited"|}
        (s (failed |> member "msg" |> member "error" |> member "message"));
      Alcotest.(check string) "the exit frame" {|{"status":{"exitCode":7}}|} (s (member "exit" exit))
  | l -> Alcotest.failf "frames: %s" (s (`List l)));
  (* Told: agentd exits with the agent's status, well before the linger. *)
  (match Eio.Process.await agentd with
  | `Exited 7 -> ()
  | `Exited n -> Alcotest.failf "agentd exited with %d" n
  | `Signaled n -> Alcotest.failf "agentd killed by %d" n);
  ignore (Sys.command ("rm -rf " ^ Filename.quote dir))

(* C9: an "agent" that never reads its input, and has started a child. The
   host's long initialize fills the pipe; after --agent-write-timeout agentd
   kills the agent's process group, child included, and the channel ends
   with that exit. Before, the write blocked for ever. *)
let test_agent_not_reading () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let dir = Printf.sprintf "/tmp/agentd-stuck-%d" (Unix.getpid ()) in
  mkdir_p (dir ^ "/workspace");
  Out_channel.with_open_bin (dir ^ "/token") (fun oc -> output_string oc token);
  Unix.chmod (dir ^ "/token") 0o600;
  let agent = dir ^ "/agent.sh" in
  Out_channel.with_open_bin agent (fun oc ->
      output_string oc
        (Printf.sprintf "#!/bin/sh\nsleep 300 &\necho $! > %s/child\nexec sleep 300\n" dir));
  Unix.chmod agent 0o700;
  let socket = dir ^ "/attach.sock" in
  let out_r, out_w = Eio.Process.pipe ~sw mgr in
  let agentd =
    Eio.Process.spawn ~sw mgr ~stdout:out_w
      [
        executable "agentd"; "relay"; "--adapter-cmd"; agent; "--workspace"; dir ^ "/workspace";
        "--token-file"; dir ^ "/token"; "--socket"; socket; "--mcp-socket"; dir ^ "/m/mcp.sock"; "--linger"; "30";
        "--agent-write-timeout"; "0.5";
      ]
  in
  Eio.Flow.close out_w;
  ignore Eio.Buf_read.(of_flow ~max_size:4096 out_r |> line);
  let rec child_pid n =
    match In_channel.with_open_text (dir ^ "/child") input_line with
    | l -> int_of_string (String.trim l)
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception _ when n > 0 ->
        Eio.Time.sleep clock 0.05;
        child_pid (n - 1)
  in
  let child = child_pid 60 in
  let flow = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Unix socket) in
  let r = Eio.Buf_read.of_flow ~max_size:(1 lsl 20) flow in
  let big = String.make (1024 * 1024) 'x' in
  Eio.Flow.copy_string
    (Printf.sprintf {|{"attach":{"token":"%s","epoch":1}}|} token ^ "\n"
    ^ s
        (`Assoc
          [
            ("seq", `Int 1);
            ( "msg",
              `Assoc
                [
                  ("jsonrpc", `String "2.0"); ("id", `String "1:1"); ("method", `String "initialize");
                  ("params", `Assoc [ ("padding", `String big) ]);
                ] );
          ])
    ^ "\n")
    flow;
  let lines = ref [] in
  (match
     Eio.Time.with_timeout clock 10.0 (fun () ->
         (try
            while true do
              lines := j (Eio.Buf_read.line r) :: !lines
            done
          with End_of_file | Eio.Io _ -> ());
         Ok ())
   with
  | Ok () -> ()
  | Error `Timeout -> Alcotest.failf "the channel did not end; frames: %s" (s (`List (List.rev !lines))));
  (* The frame is over 256 KiB: acknowledged at once, before the agent
     stalls. *)
  (match List.rev !lines with
  | [ _hello; ack; failed; exit ] ->
      Alcotest.(check string) "the ack" {|{"ack":1}|} (s ack);
      Alcotest.(check string) "the request fails" {|"the agent exited"|}
        (s (failed |> member "msg" |> member "error" |> member "message"));
      Alcotest.(check string) "the exit frame" {|{"status":{"signal":"SIGKILL"}}|} (s (member "exit" exit))
  | l -> Alcotest.failf "frames: %s" (s (`List l)));
  (match Eio.Process.await agentd with
  | `Exited n -> Alcotest.(check int) "agentd's status, as a shell has it" 137 n
  | `Signaled n -> Alcotest.failf "agentd killed by %d" n);
  (* The agent's child went with it. *)
  let gone () = match Unix.kill child 0 with () -> false | exception Unix.Unix_error (Unix.ESRCH, _, _) -> true in
  let rec wait n = if not (gone ()) && n > 0 then (Eio.Time.sleep clock 0.05; wait (n - 1)) in
  wait 40;
  Alcotest.(check bool) "the agent's child is gone" true (gone ());
  ignore (Sys.command ("rm -rf " ^ Filename.quote dir))

(* S9: both sockets are there when the agent's process starts; and a socket's
   directory that is not agentd's own (here, a link) stops agentd before it
   starts the agent. *)
let test_sockets_first () =
  let dir = Printf.sprintf "/tmp/agentd-first-%d" (Unix.getpid ()) in
  mkdir_p (dir ^ "/workspace");
  mkdir_p (dir ^ "/elsewhere");
  Unix.symlink (dir ^ "/elsewhere") (dir ^ "/link");
  Out_channel.with_open_bin (dir ^ "/token") (fun oc -> output_string oc token);
  Unix.chmod (dir ^ "/token") 0o600;
  let agent = dir ^ "/agent.sh" and seen = dir ^ "/seen" in
  Out_channel.with_open_bin agent (fun oc ->
      Printf.fprintf oc "#!/bin/sh\nfor s in %s/a/attach.sock %s/m/mcp.sock; do [ -S $s ] && echo there >> %s; done\necho ran >> %s\n"
        dir dir seen seen);
  Unix.chmod agent 0o755;
  let run ~socket ~mcp_socket =
    (try Sys.remove seen with Sys_error _ -> ());
    let out = Unix.openfile (dir ^ "/out") [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC; Unix.O_CLOEXEC ] 0o600 in
    let pid =
      Unix.create_process (executable "agentd")
        [|
          "agentd"; "relay"; "--adapter-cmd"; agent; "--workspace"; dir ^ "/workspace"; "--token-file"; dir ^ "/token";
          "--socket"; socket; "--mcp-socket"; mcp_socket; "--linger"; "0";
        |]
        Unix.stdin out out
    in
    Unix.close out;
    let _, status = Unix.waitpid [] pid in
    let read f = try In_channel.with_open_bin f In_channel.input_all with Sys_error _ -> "" in
    (status, read seen, read (dir ^ "/out"))
  in
  let attach = dir ^ "/a/attach.sock" and mcp = dir ^ "/m/mcp.sock" in
  let status, saw, _ = run ~socket:attach ~mcp_socket:mcp in
  Alcotest.(check string) "both before the agent" "there\nthere\nran\n" saw;
  Alcotest.(check bool) "the agent's status" true (status = Unix.WEXITED 0);
  Alcotest.(check int) "the attach socket's directory" 0o700 (Unix.stat (dir ^ "/a")).Unix.st_perm;
  Alcotest.(check int) "the bridges' socket's directory" 0o755 (Unix.stat (dir ^ "/m")).Unix.st_perm;
  (* Started again, as a container is: its own directories are taken. *)
  let _, saw, _ = run ~socket:attach ~mcp_socket:mcp in
  Alcotest.(check string) "again" "there\nthere\nran\n" saw;
  List.iter
    (fun (what, socket, mcp_socket) ->
      let status, saw, out = run ~socket ~mcp_socket in
      Alcotest.(check bool) (what ^ ": refused") true (status <> Unix.WEXITED 0);
      Alcotest.(check string) (what ^ ": the agent did not run") "" saw;
      Alcotest.(check bool) (what ^ ": says which: " ^ out) true
        (List.mem (dir ^ "/link") (String.split_on_char ' ' out)))
    [
      ("a link for the attach socket", dir ^ "/link/attach.sock", mcp);
      ("a link for the bridges' socket", attach, dir ^ "/link/mcp.sock");
    ]

(* C12: a cancel while the mock waits for a permission ends the turn as
   cancelled, not as an ordinary end. *)
let test_cancel_permission () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let dir = Printf.sprintf "/tmp/agentd-cancel-%d" (Unix.getpid ()) in
  mkdir_p (dir ^ "/workspace");
  Out_channel.with_open_bin (dir ^ "/token") (fun oc -> output_string oc token);
  Unix.chmod (dir ^ "/token") 0o600;
  let socket = dir ^ "/attach.sock" and mcp_socket = dir ^ "/mcp.sock" in
  let out_r, out_w = Eio.Process.pipe ~sw mgr in
  let agentd =
    Eio.Process.spawn ~sw mgr ~stdout:out_w ~stderr:(Eio.Stdenv.stderr env)
      [
        executable "agentd"; "relay"; "--adapter-cmd"; executable "mock_adapter";
        "--workspace"; dir ^ "/workspace"; "--token-file"; dir ^ "/token";
        "--socket"; socket; "--mcp-socket"; mcp_socket; "--linger"; "0";
      ]
  in
  Eio.Flow.close out_w;
  ignore Eio.Buf_read.(of_flow ~max_size:4096 out_r |> line);
  let flow = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Unix socket) in
  let r = Eio.Buf_read.of_flow ~max_size:(1 lsl 24) flow in
  let send j = Eio.Flow.copy_string (s j ^ "\n") flow in
  let seq = ref 0 in
  let msg body = incr seq; send (`Assoc [ ("seq", `Int !seq); ("msg", `Assoc (("jsonrpc", `String "2.0") :: body)) ]) in
  send (`Assoc [ ("attach", `Assoc [ ("token", `String token); ("epoch", `Int 1) ]) ]);
  let next () = Eio.Time.with_timeout_exn clock 15.0 (fun () -> j (Eio.Buf_read.line r)) |> member "msg" in
  ignore (Eio.Buf_read.line r) (* hello *);
  let rec until stop = let m = next () in if stop m then m else until stop in
  msg [ ("id", `String "1:1"); ("method", `String "initialize"); ("params", `Assoc [ ("protocolVersion", `Int 1) ]) ];
  ignore (until (fun m -> member "id" m = `String "1:1"));
  msg
    [
      ("id", `String "1:2"); ("method", `String "session/new");
      ("params", `Assoc [ ("cwd", `String (dir ^ "/workspace")); ("mcpServers", `List []) ]);
    ];
  let session = until (fun m -> member "id" m = `String "1:2") |> member "result" |> member "sessionId" in
  msg [ ("id", `String "1:3"); ("method", `String "session/prompt");
        ("params", `Assoc [ ("sessionId", session); ("prompt", `List [ `Assoc [ ("type", `String "text"); ("text", `String "hi") ] ]) ]) ];
  let ask = until (fun m -> member "method" m = `String "session/request_permission") in
  msg [ ("method", `String "session/cancel"); ("params", `Assoc [ ("sessionId", session) ]) ];
  msg [ ("id", member "id" ask); ("result", `Assoc [ ("outcome", `Assoc [ ("outcome", `String "cancelled") ]) ]) ];
  let answer = until (fun m -> member "id" m = `String "1:3") in
  Alcotest.(check string) "the turn's end" {|"cancelled"|} (s (answer |> member "result" |> member "stopReason"));
  Eio.Flow.close flow;
  Eio.Process.signal agentd Sys.sigterm;
  ignore (Eio.Process.await agentd)

(* MCP over ACP: the host declares an [acp] server; the mock adapter, which
   does not support them, gets the bridge (agentd mcp-relay) instead, and
   uses it as an MCP client of today would. The host sees exactly the RFD:
   mcp/message requests carrying 2026-07-28 with the required _meta. *)
let test_mcp_over_acp () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let dir = Printf.sprintf "/tmp/agentd-mcp-%d" (Unix.getpid ()) in
  mkdir_p (dir ^ "/workspace");
  Out_channel.with_open_bin (dir ^ "/token") (fun oc -> output_string oc token);
  Unix.chmod (dir ^ "/token") 0o600;
  let socket = dir ^ "/attach.sock" and mcp_socket = dir ^ "/mcp.sock" in
  let out_r, out_w = Eio.Process.pipe ~sw mgr in
  let agentd =
    Eio.Process.spawn ~sw mgr ~stdout:out_w ~stderr:(Eio.Stdenv.stderr env)
      [
        executable "agentd"; "relay"; "--adapter-cmd"; executable "mock_adapter";
        "--workspace"; dir ^ "/workspace"; "--token-file"; dir ^ "/token";
        "--socket"; socket; "--mcp-socket"; mcp_socket; "--linger"; "0";
      ]
  in
  Eio.Flow.close out_w;
  ignore Eio.Buf_read.(of_flow ~max_size:4096 out_r |> line);
  let flow = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Unix socket) in
  let r = Eio.Buf_read.of_flow ~max_size:(1 lsl 24) flow in
  let send j = Eio.Flow.copy_string (s j ^ "\n") flow in
  let seq = ref 0 in
  let msg body = incr seq; send (`Assoc [ ("seq", `Int !seq); ("msg", `Assoc (("jsonrpc", `String "2.0") :: body)) ]) in
  send (`Assoc [ ("attach", `Assoc [ ("token", `String token); ("epoch", `Int 1) ]) ]);
  let next () = Eio.Time.with_timeout_exn clock 15.0 (fun () -> j (Eio.Buf_read.line r)) |> member "msg" in
  ignore (Eio.Buf_read.line r) (* hello *);
  let rec until stop = let m = next () in if stop m then m else until stop in
  msg [ ("id", `String "1:1"); ("method", `String "initialize"); ("params", `Assoc [ ("protocolVersion", `Int 1) ]) ];
  let init = until (fun m -> member "id" m = `String "1:1") in
  Alcotest.(check string) "the host is told acp servers are taken" "true"
    (s (init |> member "result" |> member "agentCapabilities" |> member "mcpCapabilities" |> member "acp"));
  msg
    [
      ("id", `String "1:2"); ("method", `String "session/new");
      ( "params",
        `Assoc
          [
            ("cwd", `String (dir ^ "/workspace"));
            ("mcpServers", `List [ `Assoc [ ("type", `String "acp"); ("name", `String "board"); ("serverId", `String "board:t1") ] ]);
          ] );
    ];
  let session = until (fun m -> member "id" m = `String "1:2") |> member "result" |> member "sessionId" in
  msg [ ("id", `String "1:3"); ("method", `String "session/prompt");
        ("params", `Assoc [ ("sessionId", session); ("prompt", `List [ `Assoc [ ("type", `String "text"); ("text", `String "mcp") ] ]) ]) ];
  (* Serve MCP as an RFD host would, until the turn's permission request. *)
  let methods = ref [] and text = Buffer.create 256 in
  let rec serve () =
    let m = next () in
    (match m |> member "params" |> member "update" |> member "content" |> member "text" with
    | `String t -> Buffer.add_string text t
    | _ -> ());
    match member "method" m with
    | `String "mcp/message" ->
        let p = member "params" m in
        let inner = member "method" p in
        methods := s inner :: !methods;
        let meta = p |> member "params" |> member "_meta" in
        if member "serverId" p <> `String "board:t1" then Alcotest.fail "serverId";
        (match member "requestId" p with `String _ -> () | _ -> Alcotest.fail "no requestId");
        if member "io.modelcontextprotocol/protocolVersion" meta <> `String "2026-07-28" then Alcotest.failf "_meta: %s" (s meta);
        if member "io.modelcontextprotocol/clientCapabilities" meta = `Null then Alcotest.fail "no clientCapabilities";
        let inner_result =
          match inner with
          | `String "server/discover" ->
              `Assoc [ ("resultType", `String "complete"); ("supportedVersions", `List [ `String "2026-07-28" ]);
                       ("capabilities", `Assoc [ ("tools", `Assoc []) ]);
                       ("_meta", `Assoc [ ("io.modelcontextprotocol/serverInfo", `Assoc [ ("name", `String "fake-board"); ("version", `String "1") ]) ]) ]
          | `String "tools/list" ->
              `Assoc [ ("resultType", `String "complete"); ("ttlMs", `Int 1000); ("cacheScope", `String "private");
                       ("tools", `List [ `Assoc [ ("name", `String "echo"); ("inputSchema", `Assoc [ ("type", `String "object") ]) ] ]) ]
          | `String "tools/call" ->
              let arg = p |> member "params" |> member "arguments" |> member "text" in
              `Assoc [ ("resultType", `String "complete");
                       ("content", `List [ `Assoc [ ("type", `String "text"); ("text", `String ("echo: " ^ (match arg with `String a -> a | _ -> "?"))) ] ]) ]
          | _ -> Alcotest.failf "unexpected MCP method %s" (s inner)
        in
        msg [ ("id", member "id" m); ("result", `Assoc [ ("result", inner_result) ]) ];
        serve ()
    | `String "session/request_permission" ->
        msg [ ("id", member "id" m); ("result", `Assoc [ ("outcome", `Assoc [ ("outcome", `String "cancelled") ]) ]) ];
        serve ()
    | _ when member "id" m = `String "1:3" -> ()
    | _ -> serve ()
  in
  serve ();
  Alcotest.(check (list string)) "what reached the host, in order"
    [ {|"server/discover"|}; {|"tools/list"|}; {|"tools/call"|} ] (List.rev !methods);
  let t = Buffer.contents text in
  let contains n = let ln = String.length n and lh = String.length t in
    let rec at i = i + ln <= lh && (String.sub t i ln = n || at (i + 1)) in at 0 in
  if not (contains "MCP board (fake-board): tools echo; echo: hi") then Alcotest.failf "the agent saw: %s" t;
  (* A bridge for an undeclared server is refused. *)
  let bridge = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Unix mcp_socket) in
  Eio.Flow.copy_string {|{"mcp":{"serverId":"other"}}|} bridge;
  Eio.Flow.copy_string "\n" bridge;
  (match member "error" (j Eio.Buf_read.(of_flow ~max_size:4096 bridge |> line)) with
  | `Null -> Alcotest.fail "an undeclared server was accepted"
  | _ -> ());
  Eio.Process.signal agentd Sys.sigterm;
  ignore (Eio.Process.await agentd);
  ignore (Sys.command ("rm -rf " ^ Filename.quote dir))

(* agentd signal, the helper agentd runs as the agent to signal its
   processes (gsjee8gp): a pid, a group, one already gone; a target it may
   not signal is named on stderr, with exit 1; 0 and -1 are refused. *)
let test_signal_helper () =
  let agentd = executable "agentd" in
  let dir = Printf.sprintf "/tmp/agentd-signal-%d" (Unix.getpid ()) in
  mkdir_p dir;
  let err = dir ^ "/stderr" in
  let run args =
    let fd = Unix.openfile err [ Unix.O_WRONLY; O_CREAT; O_TRUNC; O_CLOEXEC ] 0o600 in
    let pid =
      Unix.create_process agentd (Array.of_list (agentd :: "signal" :: args)) Unix.stdin Unix.stdout fd
    in
    Unix.close fd;
    match Unix.waitpid [] pid with
    | _, Unix.WEXITED n -> (n, In_channel.with_open_bin err In_channel.input_all)
    | _ -> Alcotest.fail "agentd signal was killed"
  in
  let signaled pid =
    match Unix.waitpid [] pid with _, Unix.WSIGNALED n -> n | _ -> Alcotest.fail "not signalled"
  in
  (* A pid. *)
  let sleeper = Unix.create_process "sleep" [| "sleep"; "30" |] Unix.stdin Unix.stdout Unix.stderr in
  Alcotest.(check int) "a pid: exit" 0 (fst (run [ "KILL"; "--"; string_of_int sleeper ]));
  Alcotest.(check int) "a pid: killed" Sys.sigkill (signaled sleeper);
  (* A group of two: a shell in its own session, and its child. *)
  let leader =
    match Unix.fork () with
    | 0 -> (
        ignore (Unix.setsid ());
        try Unix.execv "/bin/sh" [| "sh"; "-c"; "sleep 30 & exec sleep 30" |] with Unix.Unix_error _ -> Unix._exit 127)
    | pid -> pid
  in
  Unix.sleepf 0.2;
  Alcotest.(check int) "a group: exit" 0 (fst (run [ "TERM"; "--"; "-" ^ string_of_int leader ]));
  Alcotest.(check int) "a group: its leader" Sys.sigterm (signaled leader);
  let rec gone n =
    match Unix.kill (-leader) 0 with
    | () -> if n = 0 then false else (Unix.sleepf 0.05; gone (n - 1))
    | exception Unix.Unix_error (Unix.ESRCH, _, _) -> true
  in
  Alcotest.(check bool) "a group: all of it" true (gone 40);
  (* Gone already. *)
  Alcotest.(check int) "gone already" 0 (fst (run [ "KILL"; "--"; string_of_int sleeper ]));
  (* Not ours: init's (a root process), unless we are root. *)
  if Unix.geteuid () <> 0 then (
    let code, text = run [ "TERM"; "--"; "1" ] in
    (* 2: every failure was EPERM (a terminal's wrapper still root, for
       one), which agentd may try again. *)
    Alcotest.(check int) "not ours: exit" 2 code;
    Alcotest.(check bool) ("not ours: named: " ^ text) true (String.starts_with ~prefix:"1: " text));
  List.iter
    (fun t -> Alcotest.(check bool) ("refused: " ^ t) true (fst (run [ "KILL"; "--"; t ]) <> 0))
    [ "0"; "-1" ];
  ignore (Sys.command ("rm -rf " ^ Filename.quote dir))

(* agentd cgroup-clean, run as the agent to remove the cgroups below an
   adapter's (5czy1k4d): it refuses any directory but an adapter's cgroup,
   /sys/fs/cgroup/agent/adapter-N, removing nothing. *)
let test_cgroup_clean_refuses () =
  let agentd = executable "agentd" in
  let dir = Printf.sprintf "/tmp/agentd-cgclean-%d" (Unix.getpid ()) in
  mkdir_p (dir ^ "/x");
  let run target =
    let null = Unix.openfile "/dev/null" [ Unix.O_WRONLY; O_CLOEXEC ] 0 in
    let pid = Unix.create_process agentd [| agentd; "cgroup-clean"; target |] Unix.stdin null null in
    Unix.close null;
    match Unix.waitpid [] pid with _, Unix.WEXITED n -> n | _ -> Alcotest.fail "killed"
  in
  List.iter
    (fun target -> Alcotest.(check int) ("refused: " ^ target) 124 (run target))
    [
      dir; "/sys/fs/cgroup"; "/sys/fs/cgroup/agent"; "/sys/fs/cgroup/agent/adapter-"; "/sys/fs/cgroup/agent/adapter-1x";
      "/sys/fs/cgroup/agent/adapter-1/.."; "/sys/fs/cgroup/agent/adapter-1/s";
    ];
  Alcotest.(check bool) "nothing removed" true (Sys.file_exists (dir ^ "/x"));
  ignore (Sys.command ("rm -rf " ^ Filename.quote dir))

(* ynjf6zhy: [enter-cgroup --existing] refuses, with 125 and nothing
   executed, a DIR that is not agent/adapter-N, or not a cgroup. *)
let test_enter_existing_refuses () =
  let agentd = executable "agentd" in
  let me = (Unix.getpwuid (Unix.getuid ())).pw_name in
  let marker = Printf.sprintf "/tmp/agentd-enter-existing-%d" (Unix.getpid ()) in
  let run target =
    let null = Unix.openfile "/dev/null" [ Unix.O_WRONLY; O_CLOEXEC ] 0 in
    let pid =
      Unix.create_process agentd
        [| agentd; "enter-cgroup"; "--existing"; "--agent-user"; me; target; "--"; "touch"; marker |]
        Unix.stdin null null
    in
    Unix.close null;
    match Unix.waitpid [] pid with _, Unix.WEXITED n -> n | _ -> Alcotest.fail "killed"
  in
  List.iter
    (fun target ->
      Alcotest.(check int) ("refused: " ^ target) 125 (run target);
      Alcotest.(check bool) "nothing executed" false (Sys.file_exists marker))
    [
      "/tmp"; "/sys/fs/cgroup"; "/sys/fs/cgroup/agent"; "/sys/fs/cgroup/agent/adapter-"; "/sys/fs/cgroup/agent/adapter-1x";
      "/sys/fs/cgroup/agent/adapter-1/.."; "/sys/fs/cgroup/agent/adapter-1/s";
      (* The right form, but no such cgroup here. *)
      "/sys/fs/cgroup/agent/adapter-999999";
    ]

let () =
  Alcotest.run "relay-mode"
    [
      ( "relay-mode",
        [
          Alcotest.test_case "drive, detach mid-turn, reattach" `Quick test_relay;
          Alcotest.test_case "the agent exits" `Quick test_agent_exit;
          Alcotest.test_case "the agent does not read" `Quick test_agent_not_reading;
          Alcotest.test_case "the sockets come before the agent" `Quick test_sockets_first;
          Alcotest.test_case "cancel while a permission waits" `Quick test_cancel_permission;
          Alcotest.test_case "MCP over ACP, through the bridge" `Quick test_mcp_over_acp;
          Alcotest.test_case "agentd signal" `Quick test_signal_helper;
          Alcotest.test_case "agentd cgroup-clean refuses" `Quick test_cgroup_clean_refuses;
          Alcotest.test_case "agentd enter-cgroup --existing refuses" `Quick test_enter_existing_refuses;
        ] );
    ]
