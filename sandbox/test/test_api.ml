(* Control's API over HTTP, on a stand-in for podman (harness.ml): who may ask,
   and what reaches a podman command line. *)

open Harness

let contains = Helpers.contains

(* Every route: its method and its path, as in the README's table. *)
let routes =
  [
    ("GET", "/v1/info");
    ("GET", "/v1/images");
    ("GET", "/v1/sandboxes");
    ("GET", "/v1/volumes");
    ("GET", "/v1/events");
    ("PUT", "/v1/sandboxes/KEY");
    ("GET", "/v1/sandboxes/ID");
    ("DELETE", "/v1/sandboxes/ID");
    ("GET", "/v1/sandboxes/ID/busy");
    ("GET", "/v1/sandboxes/ID/logs");
    ("GET", "/v1/sandboxes/ID/export");
    ("POST", "/v1/sandboxes/ID/suspend");
    ("POST", "/v1/sandboxes/ID/resume");
    ("PUT", "/v1/sandboxes/ID/import");
    ("DELETE", "/v1/sandboxes/ID/upstream");
    ("GET", "/v1/sandboxes/ID/git");
    ("GET", "/v1/sandboxes/ID/attach");
    ("GET", "/v1/sandboxes/ID/agentd/…");
    ("POST", "/v1/sandboxes/ID/agentd/…");
    ("DELETE", "/v1/sandboxes/ID/agentd/…");
  ]

let replace ~sub ~by s =
  let n = String.length sub in
  let rec go i =
    if i + n > String.length s then s
    else if String.sub s i n = sub then String.sub s 0 i ^ by ^ String.sub s (i + n) (String.length s - i - n)
    else go (i + 1)
  in
  go 0

let target ?(id = "abscind-0123456789abcdef") path =
  path |> replace ~sub:"ID" ~by:id |> replace ~sub:"KEY" ~by:"a-key" |> replace ~sub:"…" ~by:"sessions"

let body_of path = if contains path "/import" then ("application/x-git-bundle", "a bundle") else ("application/json", "{}")

let ask t ?whole ?host ?(headers = [ authorization ]) meth path ~target =
  if meth = "GET" || meth = "DELETE" then request t ?whole ?host ~headers meth target
  else
    let media, body = body_of path in
    request t ?whole ?host ~headers:(("content-type", media) :: headers) ~body meth target

(* The README's table has these routes and no other: one that is added there
   is added here. *)
let test_routes () =
  let rows =
    In_channel.with_open_bin "../README.md" In_channel.input_all
    |> String.split_on_char '\n'
    |> List.filter_map (fun l ->
           match String.split_on_char '`' l with
           | "| " :: route :: _ when contains route "/v1/" -> (
               let path p = List.hd (String.split_on_char '[' (List.hd (String.split_on_char '?' p))) in
               match String.split_on_char ' ' route with
               | [ p ] -> Some [ ("GET", path p); ("POST", path p); ("DELETE", path p) ]
               | m :: p :: _ -> Some [ (m, path p) ]
               | [] -> None)
           | _ -> None)
    |> List.concat
  in
  (* Described apart from the table. *)
  let busy = ("GET", "/v1/sandboxes/ID/busy") in
  Alcotest.(check (list (pair string string)))
    "the README's" (List.sort compare routes)
    (List.sort compare (busy :: rows))

(* All that is in control's directory: the names, and the contents. *)
let rec tree path =
  match Unix.lstat path with
  | { Unix.st_kind = S_DIR; _ } ->
      List.concat_map (fun f -> tree (Filename.concat path f)) (List.sort compare (Array.to_list (Sys.readdir path)))
  | _ -> [ (path, Digest.to_hex (Digest.file path)) ]

(* [status] on each of [paths], and nothing done: no command, no file. *)
let refused t ~what ~status paths f =
  let before = tree t.ctx.state_dir in
  List.iter
    (fun (meth, path) ->
      let a = f meth path in
      let what = Printf.sprintf "%s %s, %s" meth path what in
      Alcotest.(check int) what status a.status;
      Alcotest.(check bool) (what ^ ": the token is not in the answer") false (contains (a.head ^ a.body) token);
      Alcotest.(check (list (list string))) (what ^ ": no command") [] (List.map (fun c -> c.Standin_state.args) (commands t)))
    paths;
  Alcotest.(check (list (pair string string))) (what ^ ": no file") before (tree t.ctx.state_dir)

(* And paths that are no route. *)
let everywhere = routes @ [ ("GET", "/v1"); ("GET", "/v1/nothing"); ("POST", "/"); ("GET", "/nothing"); ("PATCH", "/v1/info") ]

let test_token () =
  run @@ fun t ->
  let n = String.length token in
  List.iter
    (fun (what, headers) ->
      refused t ~what ~status:401 everywhere (fun meth path -> ask t ~headers meth path ~target:(target path)))
    [
      ("no token", []);
      ("an empty one", [ ("authorization", "Bearer ") ]);
      ("another", [ ("authorization", "Bearer " ^ String.make n '0') ]);
      ("its beginning", [ ("authorization", "Bearer " ^ String.sub token 0 (n - 1)) ]);
      ("with more after it", [ ("authorization", "Bearer " ^ token ^ "7") ]);
      ("without a scheme", [ ("authorization", token) ]);
      ("as a password", [ ("authorization", "Basic " ^ Base64.encode_string ("control:" ^ token)) ]);
      ("in the cookie of old", [ ("cookie", "abscind_control=" ^ token) ]);
    ];
  refused t ~what:"in the query" ~status:401 everywhere (fun meth path ->
      ask t ~headers:[] meth path ~target:(target path ^ "?token=" ^ token))

(* With it, each route does something: the tests above are of routes that
   exist, and of a token that opens them. *)
let test_with_token () =
  run @@ fun t ->
  List.iter
    (fun (meth, path) ->
      let a = ask t ~whole:(path <> "/v1/events") meth path ~target:(target path) in
      Alcotest.(check bool) (Printf.sprintf "%s %s: %d" meth path a.status) false (List.mem a.status [ 401; 403; 405 ]);
      Alcotest.(check bool) (Printf.sprintf "%s %s is a route" meth path) false (contains a.body "no such route"))
    routes;
  (* And what it does shows where the tests above look. *)
  let record = Yojson.Safe.from_string (put t "another-key" (`Assoc [ ("agent", `String "mock") ])).body in
  Alcotest.(check (option string)) "created" (Some "running") (Helpers.string_member "state" record);
  Alcotest.(check bool) "by podman run" true
    (List.exists (fun c -> match c.Standin_state.args with "run" :: _ -> true | _ -> false) (commands t));
  Alcotest.(check bool) "and by files" true
    (let id = (Spec.Name.of_key "another-key" :> string) in
     List.exists (fun (path, _) -> contains path id) (tree t.ctx.state_dir))

let test_host () =
  run @@ fun t ->
  let all = ("GET", "/") :: everywhere in
  List.iter
    (fun (what, host) -> refused t ~what ~status:403 all (fun meth path -> ask t ~host meth path ~target:(target path)))
    [
      ("another host", Some "example.com");
      ("one that begins like it", Some (Printf.sprintf "127.0.0.1.example.com:%d" t.port));
      ("one that ends like it", Some (Printf.sprintf "example.localhost:%d" t.port));
      ("an empty one", Some "");
      ("none", None);
    ]

let test_websocket () =
  run @@ fun t ->
  let attach = [ ("GET", "/v1/sandboxes/ID/attach") ] in
  let upgrade =
    [
      authorization; ("connection", "Upgrade"); ("upgrade", "websocket"); ("sec-websocket-version", "13");
      ("sec-websocket-key", "dGhlIHNhbXBsZSBub25jZQ==");
    ]
  in
  List.iter
    (fun (what, header) ->
      refused t ~what ~status:403 attach (fun meth path ->
          ask t ~whole:false ~headers:(header :: upgrade) meth path ~target:(target path)))
    [
      ("from another site", ("origin", "http://example.com"));
      ("from another port", ("origin", "http://127.0.0.1:1"));
      ("from a file", ("origin", "null"));
      ("cross-site", ("sec-fetch-site", "cross-site"));
      ("same-site", ("sec-fetch-site", "same-site"));
    ]

(* The one answer without the token. *)
let test_page () =
  run @@ fun t ->
  let a = request t ~headers:[] "GET" "/" in
  Alcotest.(check int) "the page" 200 a.status;
  Alcotest.(check bool) "has no token" false (contains (a.head ^ a.body) token);
  Alcotest.(check bool) "nor does its form with a token sent" false (contains (request t "GET" "/").body token);
  Alcotest.(check int) "no command" 0 (List.length (commands t))

(* S10: what is not the name of a sandbox never reaches podman. *)
let test_names () =
  run @@ fun t ->
  let with_id = List.filter (fun (_, p) -> contains p "/ID") routes in
  List.iter
    (fun id ->
      refused t ~what:("the id " ^ id) ~status:404 with_id (fun meth path -> ask t meth path ~target:(target ~id path)))
    [
      "--help"; "-a"; "--all"; "%2D%2Dforce"; "*"; "%2E%2E"; "..%2Flock"; "abscind-"; "0123456789abcdef";
      (* One digit less, one more, capitals, something after or before. *)
      "abscind-0123456789abcde"; "abscind-0123456789abcdef0"; "abscind-0123456789ABCDEF"; "ABSCIND-0123456789abcdef";
      "abscind-0123456789abcdef%0A"; "abscind-0123456789abcdef%00"; "abscind-0123456789abcdef%20--all";
      "%20abscind-0123456789abcdef"; "abscind-0123456789abcdef%2F..";
      (* Control's own proxy, and what belongs to a sandbox. *)
      Policy.proxy_name t.ctx; "abscind-0123456789abcdef-net"; "abscind-0123456789abcdef-workspace";
    ]

(* Podman lists an image once for each of its tags (w5wa7zgb). *)
let test_images () =
  run @@ fun t ->
  let names = [ claude_image; "localhost/abscind-agent-claude:check"; "docker.io/library/other:1" ] in
  change t (fun s ->
      {
        s with
        images =
          List.map (fun (i : Standin_state.image) -> if List.mem claude_image i.names then { i with names } else i) s.images;
      });
  let l = match Helpers.member "images" (Yojson.Safe.from_string (request t "GET" "/v1/images").body) with Some (`List l) -> l | _ -> [] in
  let strings k i = match Helpers.member k i with Some (`List l) -> List.filter_map (function `String s -> Some s | _ -> None) l | _ -> [] in
  Alcotest.(check (slist (list string) compare))
    "each once, with its names of ours, and not the proxy's"
    [ [ claude_image; "localhost/abscind-agent-claude:check" ]; [ vibe_image ] ]
    (List.map (strings "names") l);
  Alcotest.(check (slist (list string) compare)) "and its agents" [ [ "claude"; "mock" ]; [ "vibe"; "mock" ] ] (List.map (strings "agents") l)

let () =
  Alcotest.run "api"
    [
      ( "who may ask",
        [
          Alcotest.test_case "the routes are the README's" `Quick test_routes;
          Alcotest.test_case "without the token" `Quick test_token;
          Alcotest.test_case "with it" `Quick test_with_token;
          Alcotest.test_case "another Host" `Quick test_host;
          Alcotest.test_case "a WebSocket from elsewhere" `Quick test_websocket;
          Alcotest.test_case "the page" `Quick test_page;
        ] );
      ("names", [ Alcotest.test_case "what is not a sandbox's" `Quick test_names ]);
      ("images", [ Alcotest.test_case "with several tags" `Quick test_images ]);
    ]
