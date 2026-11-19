(* An ACP host attaching to a relay-mode mock sandbox through control's
   WebSocket (GET /v1/sandboxes/ID/attach), for sandbox/scripts/api_check.sh:
   it drives a session, detaches in the middle of a turn, attaches again and
   loses nothing; a stale epoch is refused before the upgrade.

   Usage: attach_check PORT TOKEN SANDBOX_ID. Prints "ok …" lines; exits
   non-zero on the first failure. *)

let port = int_of_string Sys.argv.(1)
let token = Sys.argv.(2)
let id = Sys.argv.(3)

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
  let seen = ref [] and last_seq = ref 0 in
  let rec until ws stop =
    match next ws with
    | None -> fail "the connection ended"
    | Some f -> (
        match member "seq" f with
        | `Int n ->
            let msg = member "msg" f in
            if n > !last_seq then (
              last_seq := n;
              seen := msg :: !seen);
            if stop msg then msg else until ws stop
        | _ -> until ws stop)
  in
  let response_to i msg = member "id" msg = `String i && member "method" msg = `Null in
  (* 1. Attach, initialize, a session, a turn up to its permission request. *)
  let ws = attach "epoch=1" in
  let hello = Option.get (next ws) in
  let channel = match hello |> member "hello" |> member "channel" with `String c -> c | _ -> fail "no hello: %s" (s hello) in
  pass "attached through control: hello";
  request ws "1:1" "initialize" (`Assoc [ ("protocolVersion", `Int 1); ("clientCapabilities", `Assoc []) ]);
  ignore (until ws (response_to "1:1"));
  request ws "1:2" "session/new" (`Assoc [ ("cwd", `String "/workspace"); ("mcpServers", `List []) ]);
  let session =
    match until ws (response_to "1:2") |> member "result" |> member "sessionId" with
    | `String i -> i
    | other -> fail "session/new: %s" (s other)
  in
  pass "initialize and session/new";
  request ws "1:3" "session/prompt"
    (`Assoc
      [
        ("sessionId", `String session);
        ("prompt", `List [ `Assoc [ ("type", `String "text"); ("text", `String "terminal slow") ] ]);
      ]);
  let permission = until ws (fun m -> member "method" m = `String "session/request_permission") in
  let processed = !last_seq in
  pass "a turn, up to its permission request";
  (* 2. Detach mid-turn; a lower epoch is refused with 409 before the upgrade. *)
  Websocket.close ws;
  (match connect "epoch=0" with
  | Error (status, _) when String.length status > 12 && String.sub status 9 3 = "409" -> pass "a stale epoch: 409"
  | Error (status, _) -> fail "stale epoch: %s" status
  | Ok _ -> fail "a stale epoch was accepted");
  (* 3. Reattach: the hello has our position, the request comes again. *)
  let ws = attach (Printf.sprintf "epoch=1&after=%d&channel=%s" processed channel) in
  (match next ws with
  | Some h when h |> member "hello" |> member "lastHostSeq" = `Int 3 -> ()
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
  Websocket.close ws
