(* A smoke test with real Claude Code (it spends model quota), for
   sandbox/scripts/claude_smoke.sh: a host attaches to a relay-mode Claude
   sandbox through control, declares an MCP server of type acp with one
   tool (echo), asks Claude to call it, and serves it as an RFD host does
   (mcp/message, MCP 2026-07-28). Permission requests are allowed for that
   tool only and refused otherwise.

   Usage: claude_smoke PORT TOKEN SANDBOX_ID. Prints what happens; exits
   non-zero if the tool call did not reach the host or its answer did not
   reach Claude. *)

let port = int_of_string Sys.argv.(1)
let token = Sys.argv.(2)
let id = Sys.argv.(3)
let marker = Printf.sprintf "abscind-%06d" (Random.State.int (Random.State.make_self_init ()) 1_000_000)

let fail fmt = Printf.ksprintf (fun m -> prerr_endline ("FAIL: " ^ m); exit 1) fmt
let say fmt = Printf.ksprintf print_endline fmt
let j = Yojson.Safe.from_string
let s = Yojson.Safe.to_string
let member k = function `Assoc l -> Option.value (List.assoc_opt k l) ~default:`Null | _ -> `Null
let contains h n =
  let lh = String.length h and ln = String.length n in
  let rec at i = i + ln <= lh && (String.sub h i ln = n || at (i + 1)) in
  at 0

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let flow = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  let ws =
    match
      Websocket.Client.connect ~sw flow ~host:"127.0.0.1"
        ~resource:(Printf.sprintf "/v1/sandboxes/%s/attach?epoch=1" id)
        ~headers:[ ("Authorization", "Bearer " ^ token) ]
    with
    | Ok ws -> ws
    | Error (status, body) -> fail "attach: %s %s" status body
  in
  let host_seq = ref 0 in
  let send msg =
    incr host_seq;
    Websocket.send_text ws (s (`Assoc [ ("seq", `Int !host_seq); ("msg", msg) ]))
  in
  let rpc fields = `Assoc (("jsonrpc", `String "2.0") :: fields) in
  let next () =
    match Eio.Time.with_timeout_exn clock 300.0 (fun () -> Websocket.receive ws) with
    | Ok (Websocket.Text t) -> j t
    | _ -> fail "the connection ended"
  in
  let tool_called = ref false and text = Buffer.create 1024 in
  let serve_mcp msg =
    let p = member "params" msg in
    let inner = match member "method" p with `String m -> m | _ -> "?" in
    say "  host: mcp/message %s" inner;
    let result =
      match inner with
      | "server/discover" ->
          `Assoc
            [
              ("resultType", `String "complete");
              ("supportedVersions", `List [ `String "2026-07-28" ]);
              ("capabilities", `Assoc [ ("tools", `Assoc []) ]);
              ( "_meta",
                `Assoc [ ("io.modelcontextprotocol/serverInfo", `Assoc [ ("name", `String "smoke"); ("version", `String "1") ]) ] );
            ]
      | "tools/list" ->
          `Assoc
            [
              ("resultType", `String "complete");
              ( "tools",
                `List
                  [
                    `Assoc
                      [
                        ("name", `String "echo");
                        ("description", `String "Returns its text argument, with a marker the host adds.");
                        ( "inputSchema",
                          `Assoc
                            [
                              ("type", `String "object");
                              ("properties", `Assoc [ ("text", `Assoc [ ("type", `String "string") ]) ]);
                              ("required", `List [ `String "text" ]);
                            ] );
                      ];
                  ] );
            ]
      | "tools/call" ->
          tool_called := true;
          let arg = match p |> member "params" |> member "arguments" |> member "text" with `String a -> a | _ -> "" in
          say "  host: echo called with %S" arg;
          `Assoc
            [
              ("resultType", `String "complete");
              ("content", `List [ `Assoc [ ("type", `String "text"); ("text", `String (arg ^ " " ^ marker)) ] ]);
            ]
      | m ->
          say "  host: (unexpected MCP method %s)" m;
          `Assoc [ ("resultType", `String "complete") ]
    in
    send (rpc [ ("id", member "id" msg); ("result", `Assoc [ ("result", result) ]) ])
  in
  let permission msg =
    let p = member "params" msg in
    let tool = p |> member "toolCall" in
    let allow = contains (s tool) "echo" in
    say "  host: permission for %s: %s" (s (member "title" tool)) (if allow then "allowed" else "refused");
    let options = match member "options" p with `List l -> l | _ -> [] in
    let pick kind =
      List.find_map (fun o -> if member "kind" o = `String kind then Some (member "optionId" o) else None) options
    in
    let outcome =
      match (if allow then pick "allow_once" else pick "reject_once") with
      | Some opt -> `Assoc [ ("outcome", `String "selected"); ("optionId", opt) ]
      | None -> `Assoc [ ("outcome", `String "cancelled") ]
    in
    send (rpc [ ("id", member "id" msg); ("result", `Assoc [ ("outcome", outcome) ]) ])
  in
  (* Read until the answer to [id], serving what comes meanwhile. *)
  let rec until rid =
    let f = next () in
    let msg = member "msg" f in
    (match (member "method" msg, member "id" msg) with
    | `String "mcp/message", `Null -> ()
    | `String "mcp/message", _ -> serve_mcp msg
    | `String "session/request_permission", _ -> permission msg
    | `String "session/update", _ -> (
        let u = msg |> member "params" |> member "update" in
        match (member "sessionUpdate" u, u |> member "content" |> member "text") with
        | `String "agent_message_chunk", `String t -> Buffer.add_string text t
        | `String ("tool_call" | "tool_call_update"), _ ->
            say "  agent: %s %s" (s (member "sessionUpdate" u)) (s (member "title" u))
        | _ -> ())
    | _ -> ());
    if member "id" msg = `String rid && member "method" msg = `Null then msg else until rid
  in
  let request rid meth params =
    send (rpc [ ("id", `String rid); ("method", `String meth); ("params", params) ]);
    until rid
  in
  (match next () |> member "hello" with `Null -> fail "no hello" | _ -> say "attached");
  let init = request "1:1" "initialize" (`Assoc [ ("protocolVersion", `Int 1); ("clientCapabilities", `Assoc []) ]) in
  say "agent: %s, mcpCapabilities %s"
    (s (init |> member "result" |> member "agentInfo" |> member "name"))
    (s (init |> member "result" |> member "agentCapabilities" |> member "mcpCapabilities"));
  let session =
    request "1:2" "session/new"
      (`Assoc
        [
          ("cwd", `String "/workspace");
          ("mcpServers", `List [ `Assoc [ ("type", `String "acp"); ("name", `String "smoke"); ("serverId", `String "smoke:1") ] ]);
        ])
    |> member "result" |> member "sessionId"
  in
  if session = `Null then fail "session/new failed";
  say "session %s; prompting" (s session);
  let answer =
    request "1:3" "session/prompt"
      (`Assoc
        [
          ("sessionId", session);
          ( "prompt",
            `List
              [
                `Assoc
                  [
                    ("type", `String "text");
                    ( "text",
                      `String
                        "Call the echo tool of the MCP server named smoke with the text \"hello\", then reply with \
                         exactly what it returned, and nothing else. Use no other tool." );
                  ];
              ] );
        ])
  in
  let reply = Buffer.contents text in
  say "stop reason: %s" (s (answer |> member "result" |> member "stopReason"));
  say "Claude said: %s" reply;
  Websocket.close ws;
  if not !tool_called then fail "the echo tool was never called";
  if not (contains reply marker) then fail "the tool's answer (%s) did not reach Claude's reply" marker;
  say "ok: Claude called the host's tool through the bridge, and got its answer"
