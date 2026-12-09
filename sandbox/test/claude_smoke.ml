(* A smoke test with real Claude Code (it spends model quota), for
   sandbox/scripts/claude_smoke.sh: a host attaches to a relay-mode Claude
   sandbox through control, declares an MCP server of type acp with one
   tool (echo), asks Claude to call it, and serves it as an RFD host does
   (mcp/message, MCP 2026-07-28). Permission requests are allowed for that
   tool only and refused otherwise; the tool is the request's, or, when the
   request has only its id (Vibe), that of the tool_call sent before.

   With a fourth argument, [egress], a second prompt probes the egress
   proxy (A4): one web search and two fetches, one of an allowed host,
   one of a host not listed; the permission requests of the web tools
   (ACP kinds fetch and search, or titled WebSearch or WebFetch) are allowed. Only reported: what the proxy did is in its log, which
   claude_smoke.sh prints.

   Usage: claude_smoke PORT TOKEN_HEADER_FILE SANDBOX_ID [egress]. Prints what
   happens; exits non-zero if the tool call did not reach the host or its
   answer did not reach Claude. *)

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
let egress_probe = Array.length Sys.argv > 4 && Sys.argv.(4) = "egress"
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
  let attach epoch =
    let flow = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
    match
      Websocket.Client.connect ~sw flow ~host:"127.0.0.1"
        ~resource:(Printf.sprintf "/v1/sandboxes/%s/attach?epoch=%d" id epoch)
        ~headers:[ ("Authorization", "Bearer " ^ token) ]
    with
    | Ok ws -> ws
    | Error (status, body) -> fail "attach: %s %s" status body
  in
  (* A reference: SMOKE_SUSPEND reattaches after resuming. *)
  let ws = ref (attach 1) in
  let host_seq = ref 0 in
  let send msg =
    incr host_seq;
    Websocket.send_text !ws (s (`Assoc [ ("seq", `Int !host_seq); ("msg", msg) ]))
  in
  let rpc fields = `Assoc (("jsonrpc", `String "2.0") :: fields) in
  let next () =
    match Eio.Time.with_timeout_exn clock 300.0 (fun () -> Websocket.receive !ws) with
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
  (* Each tool call's title and kind as the agent last gave them, by its
     id: Vibe 3.1.5's permission request has the id and nothing else. *)
  let tool_calls = Hashtbl.create 8 in
  let note_tool_call u =
    let id = member "toolCallId" u in
    let title, kind = Option.value (Hashtbl.find_opt tool_calls id) ~default:(`Null, `Null) in
    let or_before now before = if now = `Null then before else now in
    if id <> `Null then
      Hashtbl.replace tool_calls id (or_before (member "title" u) title, or_before (member "kind" u) kind)
  in
  let permission msg =
    let p = member "params" msg in
    let tool = p |> member "toolCall" in
    note_tool_call tool;
    let title, kind =
      Option.value (Hashtbl.find_opt tool_calls (member "toolCallId" tool)) ~default:(member "title" tool, member "kind" tool)
    in
    (* The web tools by their ACP kind or their exact title, never a
       substring: a Bash call's title is its command line, which may say
       "fetch". WebSearch's permission request came without either kind. *)
    let web_tool =
      (match kind with `String ("fetch" | "search") -> true | _ -> false)
      || (match title with `String ("WebSearch" | "WebFetch") -> true | _ -> false)
    in
    (* The echo tool as Claude Code names it, and as Vibe does. *)
    let echo = match title with `String ("mcp__smoke__echo" | "mcp_smoke.echo") -> true | _ -> false in
    let allow = echo || (egress_probe && web_tool) in
    say "  host: permission for %s: %s" (s title) (if allow then "allowed" else "refused");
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
            note_tool_call u;
            say "  agent: %s %s" (s (member "sessionUpdate" u)) (s (member "title" u));
            (* How a host can tell whose tool it is. *)
            if member "sessionUpdate" u = `String "tool_call" then
              let meta k = match member "_meta" u with `Assoc _ as m -> s (member k m) | _ -> "null" in
              say "    kind %s, _meta: tool_name %s, effect_kind %s" (s (member "kind" u)) (meta "tool_name") (meta "effect_kind")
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
  let created =
    request "1:2" "session/new"
      (`Assoc
        [
          ("cwd", `String "/workspace");
          ("mcpServers", `List [ `Assoc [ ("type", `String "acp"); ("name", `String "smoke"); ("serverId", `String "smoke:1") ] ]);
        ])
    |> member "result"
  in
  let session = created |> member "sessionId" in
  (* The session's model, as the agent says it loaded it: the config
     option whose id is "model". *)
  let model_option r =
    match r |> member "configOptions" with
    | `List l -> List.find_opt (fun o -> o |> member "id" = `String "model") l
    | _ -> None
  in
  let shown r =
    match model_option r with
    | Some o ->
        Printf.sprintf "%s (of %d)" (s (o |> member "currentValue"))
          (match o |> member "options" with `List l -> List.length l | _ -> 0)
    | None -> "none"
  in
  say "model option: %s" (shown created);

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
  (* EXPECT_MODEL=M (f2n0myx4): the model the agent runs must be M. Asked of
     a second session, opened after the turn: Vibe answers the first
     session/new before its model catalog has come, with its default. *)
  (match Sys.getenv_opt "EXPECT_MODEL" with
  | Some m when m <> "" -> (
      let again = request "1:9" "session/new" (`Assoc [ ("cwd", `String "/workspace"); ("mcpServers", `List []) ]) in
      match Option.map (member "currentValue") (model_option (again |> member "result")) with
      | Some (`String v) when v = m -> say "ok: a new session runs %s" m
      | other -> fail "a new session runs %s, not %s" (match other with Some v -> s v | None -> "no model option") m)
  | _ -> ());
  (* SMOKE_SWITCH_MODEL=M: switch the session to M, then check the
     conversation went on (Claude still knows the echo's answer). *)
  (match Sys.getenv_opt "SMOKE_SWITCH_MODEL" with
  | Some m when m <> "" ->
      let changed =
        request "1:5" "session/set_config_option"
          (`Assoc [ ("sessionId", session); ("configId", `String "model"); ("value", `String m) ])
      in
      say "model switched: %s" (shown (changed |> member "result"));
      Buffer.clear text;
      let answer =
        request "1:6" "session/prompt"
          (`Assoc
            [
              ("sessionId", session);
              ( "prompt",
                `List
                  [
                    `Assoc
                      [
                        ("type", `String "text");
                        ("text", `String "What exactly did the echo tool return earlier? Reply with it only. Use no tool.");
                      ];
                  ] );
            ])
      in
      say "stop reason: %s" (s (answer |> member "result" |> member "stopReason"));
      say "Claude (on %s) said: %s" m (Buffer.contents text);
      if not (contains (Buffer.contents text) marker) then fail "the conversation was lost when switching the model"
  | _ -> ());
  (* SMOKE_SUSPEND=stop: detach, suspend and resume the sandbox through
     control, reattach (a new agentd: a new channel), reload the session,
     and check the conversation went on. *)
  (match Sys.getenv_opt "SMOKE_SUSPEND" with
  | Some mode when mode <> "" ->
      let post what =
        let ic =
          Unix.open_process_args_in "curl"
            [|
              "curl"; "-s"; "-o"; "/dev/null"; "-w"; "%{http_code}"; "-X"; "POST"; "-H";
              "@" ^ auth_file; "-H"; "content-type: application/json";
              Printf.sprintf "http://127.0.0.1:%d/v1/sandboxes/%s/%s" port id what;
            |]
        in
        let code = In_channel.input_all ic in
        ignore (Unix.close_process_in ic);
        if code <> "200" then fail "%s: HTTP %s" what code
      in
      Websocket.close !ws;
      post ("suspend?mode=" ^ mode);
      say "suspended (%s)" mode;
      post "resume";
      say "resumed; reattaching";
      ws := attach 2;
      host_seq := 0;
      (match next () |> member "hello" with `Null -> fail "no hello after resume" | _ -> ());
      ignore (request "2:1" "initialize" (`Assoc [ ("protocolVersion", `Int 1); ("clientCapabilities", `Assoc []) ]));
      let loaded =
        request "2:2" "session/load"
          (`Assoc
            [
              ("sessionId", session); ("cwd", `String "/workspace");
              ("mcpServers", `List [ `Assoc [ ("type", `String "acp"); ("name", `String "smoke"); ("serverId", `String "smoke:1") ] ]);
            ])
      in
      if member "error" loaded <> `Null then fail "session/load after resume: %s" (s loaded);
      say "session reloaded";
      Buffer.clear text;
      let answer =
        request "2:3" "session/prompt"
          (`Assoc
            [
              ("sessionId", session);
              ( "prompt",
                `List
                  [
                    `Assoc
                      [
                        ("type", `String "text");
                        ("text", `String "What exactly did the echo tool return earlier? Reply with it only. Use no tool.");
                      ];
                  ] );
            ])
      in
      say "stop reason: %s" (s (answer |> member "result" |> member "stopReason"));
      say "Claude, after resuming, said: %s" (Buffer.contents text);
      if not (contains (Buffer.contents text) marker) then fail "the conversation was lost across suspend and resume"
  | _ -> ());
  if egress_probe then (
    Buffer.clear text;
    say "egress probe: prompting";
    let answer =
      request "1:4" "session/prompt"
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
                          "Three short network checks; do not retry any of them. 1. Use the WebSearch tool to search \
                           for \"IANA example domains\". 2. Use the WebFetch tool on https://example.com/. 3. Use the \
                           WebFetch tool on https://www.iana.org/help/example-domains. Then report, one line each, \
                           whether each worked, with the exact error message if not." );
                    ];
                ] );
          ])
    in
    say "stop reason: %s" (s (answer |> member "result" |> member "stopReason"));
    say "Claude said: %s" (Buffer.contents text));
  Websocket.close !ws;
  if not !tool_called then fail "the echo tool was never called";
  if not (contains reply marker) then fail "the tool's answer (%s) did not reach Claude's reply" marker;
  say "ok: Claude called the host's tool through the bridge, and got its answer"
