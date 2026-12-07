(* An ACP host attaching to a relay-mode mock sandbox through control's
   WebSocket (GET /v1/sandboxes/ID/attach), for sandbox/scripts/api_check.sh:
   it drives a session, detaches in the middle of a turn, attaches again and
   loses nothing; a stale epoch is refused before the upgrade.

   Usage: attach_check PORT TOKEN_HEADER_FILE SANDBOX_ID [BUNDLE]. Prints "ok …" lines; exits
   non-zero on the first failure. With BUNDLE (the workspace a repository
   on branch task), it also exports during the turn (C5): refused, then
   forced with commitDirty=all, the bundle written to BUNDLE. *)

let port = int_of_string Sys.argv.(1)
(* The token, from control's header file (token-header: exactly
   "authorization: Bearer TOKEN" and a newline), whose path is the second
   argument: never the token itself on a command line (B5). Anything else
   is an error, not a silently wrong token. *)
let auth_file = Sys.argv.(2)

let token =
  let prefix = "authorization: Bearer " in
  let text = try In_channel.with_open_bin auth_file In_channel.input_all with Sys_error e -> prerr_endline ("FAIL: " ^ e); exit 1 in
  let n = String.length text and p = String.length prefix in
  if
    n > p + 1
    && String.starts_with ~prefix text
    && text.[n - 1] = '\n'
    && String.for_all (fun c -> c > ' ' && c < '\127') (String.sub text p (n - p - 1))
  then String.sub text p (n - p - 1)
  else (
    prerr_endline ("FAIL: " ^ auth_file ^ ": not one line \"authorization: Bearer TOKEN\"");
    exit 1)
let id = Sys.argv.(3)
let bundle = if Array.length Sys.argv > 4 then Some Sys.argv.(4) else None

let fail fmt = Printf.ksprintf (fun m -> prerr_endline ("FAIL: " ^ m); exit 1) fmt
let pass m = print_endline ("ok   " ^ m)
let j = Yojson.Safe.from_string
let s = Yojson.Safe.to_string
let member k = function `Assoc l -> Option.value (List.assoc_opt k l) ~default:`Null | _ -> `Null

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let connect query =
    let flow = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
    Websocket.Client.connect ~sw flow ~host:"127.0.0.1"
      ~resource:(Printf.sprintf "/v1/sandboxes/%s/attach?%s" id query)
      ~headers:[ ("Authorization", "Bearer " ^ token) ]
  in
  let attach query =
    match connect query with
    | Ok ws -> ws
    | Error (status, body) -> fail "attach %s: %s %s" query status body
  in
  let next ws =
    match Eio.Time.with_timeout_exn clock 20.0 (fun () -> Websocket.receive ws) with
    | Ok (Websocket.Text t) -> Some (j t)
    | Ok (Websocket.Binary _) -> fail "a binary message"
    | Error _ -> None
  in
  let host_seq = ref 0 in
  let send ws msg =
    incr host_seq;
    Websocket.send_text ws (s (`Assoc [ ("seq", `Int !host_seq); ("msg", msg) ]))
  in
  let request ws id meth params =
    send ws (`Assoc [ ("jsonrpc", `String "2.0"); ("id", `String id); ("method", `String meth); ("params", params) ])
  in
  let seen = ref [] and last_seq = ref 0 and mcp_calls = ref [] in
  (* An MCP server of type acp, as an RFD host serves one. *)
  let serve_mcp ws msg =
    let p = member "params" msg in
    let inner = match member "method" p with `String m -> m | _ -> "" in
    mcp_calls := inner :: !mcp_calls;
    if p |> member "params" |> member "_meta" |> member "io.modelcontextprotocol/protocolVersion" <> `String "2026-07-28"
    then fail "mcp/message without the 2026-07-28 _meta: %s" (s p);
    let result =
      match inner with
      | "server/discover" ->
          `Assoc [ ("resultType", `String "complete"); ("supportedVersions", `List [ `String "2026-07-28" ]);
                   ("capabilities", `Assoc [ ("tools", `Assoc []) ]);
                   ("_meta", `Assoc [ ("io.modelcontextprotocol/serverInfo", `Assoc [ ("name", `String "check"); ("version", `String "1") ]) ]) ]
      | "tools/list" ->
          `Assoc [ ("resultType", `String "complete"); ("tools", `List [ `Assoc [ ("name", `String "echo"); ("inputSchema", `Assoc [ ("type", `String "object") ]) ] ]) ]
      | "tools/call" ->
          `Assoc [ ("resultType", `String "complete"); ("content", `List [ `Assoc [ ("type", `String "text"); ("text", `String "echoed through the host") ] ]) ]
      | m -> fail "unexpected MCP method %s" m
    in
    send ws (`Assoc [ ("jsonrpc", `String "2.0"); ("id", member "id" msg); ("result", `Assoc [ ("result", result) ]) ])
  in
  let rec until ws stop =
    match next ws with
    | None -> fail "the connection ended"
    | Some f -> (
        match member "seq" f with
        | `Int n ->
            let msg = member "msg" f in
            let fresh = n > !last_seq in
            if fresh then (
              last_seq := n;
              seen := msg :: !seen);
            if stop msg then msg
            else (
              if fresh && member "method" msg = `String "mcp/message" then serve_mcp ws msg;
              until ws stop)
        | _ -> until ws stop)
  in
  let response_to i msg = member "id" msg = `String i && member "method" msg = `Null in
  (* 1. Attach, initialize, a session, a turn up to its permission request. *)
  let ws = attach "epoch=1" in
  let hello = Option.get (next ws) in
  let channel = match hello |> member "hello" |> member "channel" with `String c -> c | _ -> fail "no hello: %s" (s hello) in
  (* A fresh channel (c0f02gme): on one already used, agentd drops our
     frames as repeats (we number from 1) while the replay of the earlier
     answers would satisfy our waits, and the checks below would pass on
     what never happened. *)
  (match hello |> member "hello" |> member "lastHostSeq" with
  | `Int 0 -> ()
  | other ->
      fail "the channel is used (lastHostSeq %s): attach_check needs a fresh agentd (stop and resume the sandbox first)"
        (s other));
  pass "attached through control: hello";
  request ws "1:1" "initialize" (`Assoc [ ("protocolVersion", `Int 1); ("clientCapabilities", `Assoc []) ]);
  let init = until ws (response_to "1:1") in
  if init |> member "result" |> member "agentCapabilities" |> member "mcpCapabilities" |> member "acp" <> `Bool true
  then fail "acp MCP servers not advertised: %s" (s init);
  request ws "1:2" "session/new"
    (`Assoc
      [
        ("cwd", `String "/workspace");
        ("mcpServers", `List [ `Assoc [ ("type", `String "acp"); ("name", `String "board"); ("serverId", `String "check:1") ] ]);
      ]);
  let session =
    match until ws (response_to "1:2") |> member "result" |> member "sessionId" with
    | `String i -> i
    | other -> fail "session/new: %s" (s other)
  in
  pass "initialize and session/new";
  (* busy (pt6w50dr), attached and idle: false. Our own attach (a client
     of agentd's socket, connected) and the MCP bridge the agent runs for
     our server are not the agent's work. *)
  let record () =
    let ic =
      Unix.open_process_args_in "curl"
        [| "curl"; "-s"; "-H"; "@" ^ auth_file; Printf.sprintf "http://127.0.0.1:%d/v1/sandboxes/%s/busy" port id |]
    in
    let body = In_channel.input_all ic in
    ignore (Unix.close_process_in ic);
    j body
  in
  (let r = record () in
   if member "busy" r <> `Bool false
      || member "activity" r
         <> `Assoc
              [
                ("turnInProgress", `Bool false); ("prompts", `List []); ("channel", `String channel);
                ("lastSeq", `Int !last_seq); ("terminals", `Int 0); ("processes", `Int 0);
              ]
   then fail "busy, attached and idle: %s %s" (s (member "busy" r)) (s (member "activity" r)));
  pass "busy, attached and idle: false (our attach and the agent's MCP bridge are not its work)";
  request ws "1:3" "session/prompt"
    (`Assoc
      [
        ("sessionId", `String session);
        ("prompt", `List [ `Assoc [ ("type", `String "text"); ("text", `String "read terminal mcp slow") ] ]);
      ]);
  let permission = until ws (fun m -> member "method" m = `String "session/request_permission") in
  let processed = !last_seq in
  pass "a turn, up to its permission request";
  (let r = record () in
   let a = member "activity" r in
   if
     member "busy" r <> `Bool true
     || member "turnInProgress" a <> `Bool true
     || member "prompts" a <> `List [ `String "1:3" ]
     || member "channel" a <> `String channel
     || member "lastSeq" a <> `Int processed
   then fail "busy during a turn: %s %s" (s (member "busy" r)) (s a));
  pass "busy during a turn: true, turnInProgress, the prompt's id, the channel and the last seq";
  (* Suspending during a turn is refused (agentd says a turn is in
     progress), and changes nothing. *)
  (let ic =
     Unix.open_process_args_in "curl"
       [|
         "curl"; "-s"; "-o"; "/dev/null"; "-w"; "%{http_code}"; "-X"; "POST"; "-H"; "@" ^ auth_file;
         "-H"; "content-type: application/json";
         Printf.sprintf "http://127.0.0.1:%d/v1/sandboxes/%s/suspend" port id;
       |]
   in
   let code = In_channel.input_all ic in
   ignore (Unix.close_process_in ic);
   if code <> "409" then fail "suspend during a turn: %s" code);
  pass "suspend during a turn: 409";
  (* Export during the turn (C5): refused, unless forced. *)
  Option.iter
    (fun path ->
      let get query out =
        let ic =
          Unix.open_process_args_in "curl"
            [|
              "curl"; "-s"; "-o"; out; "-w"; "%{http_code}"; "-H"; "@" ^ auth_file;
              Printf.sprintf "http://127.0.0.1:%d/v1/sandboxes/%s/export?%s" port id query;
            |]
        in
        let code = In_channel.input_all ic in
        ignore (Unix.close_process_in ic);
        code
      in
      let code = get "ref=task" path in
      let body = try j (In_channel.with_open_bin path In_channel.input_all) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> `Null in
      if
        code <> "409"
        || member "reason" body <> `String "turn_in_progress"
        || member "error" body <> `String "a turn is in progress (force=1 to export anyway)"
      then fail "export during a turn: %s %s" code (s body);
      pass "export during a turn: 409 turn_in_progress";
      let code = get "ref=task&commitDirty=all&force=1" path in
      if code <> "200" then
        fail "export during a turn, forced: %s %s" code (try In_channel.with_open_bin path In_channel.input_all with Eio.Cancel.Cancelled _ as e -> raise e | _ -> "");
      pass "export during a turn, force=1 and commitDirty=all: 200";
      (* Suspend's force (xzfwzxz4), here as a pause, which keeps the
         processes, so that the turn goes on after the resume: refused
         without force, done with it. *)
      let post query out =
        let ic =
          Unix.open_process_args_in "curl"
            [|
              "curl"; "-s"; "-o"; out; "-w"; "%{http_code}"; "-X"; "POST"; "-H"; "@" ^ auth_file;
              "-H"; "content-type: application/json";
              Printf.sprintf "http://127.0.0.1:%d/v1/sandboxes/%s/%s" port id query;
            |]
        in
        let code = In_channel.input_all ic in
        ignore (Unix.close_process_in ic);
        let body = try j (In_channel.with_open_bin out In_channel.input_all) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> `Null in
        (code, body)
      in
      let out = path ^ ".suspend" in
      let code, body = post "suspend?mode=pause" out in
      if code <> "409" || member "reason" body <> `String "turn_in_progress" then
        fail "pause during a turn: %s %s" code (s body);
      let code, body = post "suspend?mode=pause&force=1" out in
      if
        code <> "200"
        || member "suspended" body <> `String "pause"
        || member "state" body <> `String "paused"
      then fail "pause during a turn, force=1: %s %s" code (s body);
      let code, body = post "resume" out in
      if code <> "200" || member "state" body <> `String "running" then fail "resume: %s %s" code (s body);
      Sys.remove out;
      pass "pause during a turn: 409 turn_in_progress; with force=1, paused (200); resumed")
    bundle;
  (* 2. Detach mid-turn; a lower epoch is refused with 409 before the upgrade. *)
  Websocket.close ws;
  (match connect "epoch=0" with
  | Error (status, _) when String.length status > 12 && String.sub status 9 3 = "409" -> pass "a stale epoch: 409"
  | Error (status, _) -> fail "stale epoch: %s" status
  | Ok _ -> fail "a stale epoch was accepted");
  (* 3. Reattach: the hello has our position, the request comes again. *)
  let ws = attach (Printf.sprintf "epoch=1&after=%d&channel=%s" processed channel) in
  (match next ws with
  | Some h when h |> member "hello" |> member "lastHostSeq" = `Int !host_seq -> ()
  | other -> fail "hello on reattach: %s" (match other with Some h -> s h | None -> "none"));
  (match next ws with
  | Some f when member "id" (member "msg" f) = member "id" permission -> pass "reattached: the permission request again"
  | other -> fail "after reattaching: %s" (match other with Some f -> s f | None -> "none"));
  send ws
    (`Assoc
      [
        ("jsonrpc", `String "2.0");
        ("id", member "id" permission);
        ("result", `Assoc [ ("outcome", `Assoc [ ("outcome", `String "selected"); ("optionId", `String "allow") ]) ]);
      ]);
  let done_ = until ws (response_to "1:3") in
  if done_ |> member "result" |> member "stopReason" <> `String "end_turn" then fail "turn: %s" (s done_);
  let text =
    String.concat ""
      (List.rev_map
         (fun m -> match m |> member "params" |> member "update" |> member "content" |> member "text" with `String t -> t | _ -> "")
         !seen)
  in
  let contains needle =
    let ln = String.length needle and lh = String.length text in
    let rec at i = i + ln <= lh && (String.sub text i ln = needle || at (i + 1)) in
    at 0
  in
  if not (contains "hello from terminal" && contains "working... 5/5" && contains "Tests passed") then
    fail "the turn's output is incomplete: %s" text;
  if List.exists (fun m -> match member "method" m with `String x -> String.starts_with ~prefix:"terminal/" x | _ -> false) !seen
  then fail "a terminal request reached the host";
  pass "the turn ended: nothing lost, the terminal ran inside";
  if not (contains "README.md says:\nwritten by the sandbox's user") then fail "fs/read_text_file: %s" text;
  pass "fs/read_text_file served inside (by the helper, as the agent's user)";
  if not (contains "MCP board (check): tools echo; echoed through the host") then fail "MCP over ACP: %s" text;
  if List.rev !mcp_calls <> [ "server/discover"; "tools/list"; "tools/call" ] then
    fail "MCP calls: %s" (String.concat ", " (List.rev !mcp_calls));
  pass "MCP over ACP: the agent called the host's tool through the bridge";
  Websocket.close ws
