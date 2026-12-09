(* What control makes of a spec, on a stand-in for podman (harness.ml): the
   container's command, where secrets go, the egress proxy's policy, and the
   record read back. *)

open Harness

let contains = Helpers.contains
let strings = Alcotest.(list string)
let json s = Yojson.Safe.from_string s
let member k j = Option.value (Helpers.member k j) ~default:`Null
let name_of key = Spec.Name.of_key key

let created t key spec =
  let a = put t key (json spec) in
  if a.status <> 201 then Alcotest.failf "%s: %d %s" key a.status a.body;
  let name = (name_of key :> string) in
  (json a.body, List.find (fun (c : Standin_state.container) -> c.name = name) (state t).containers)

let given (c : Standin_state.container) k = List.filter_map (fun (k', v) -> if k = k' then Some v else None) c.options

(* --- The container -------------------------------------------------------- *)

let test_container () =
  run @@ fun t ->
  let _, c =
    created t "plain"
      {|{"agent": "mock", "env": {"A": "b"}, "labels": {"team": "x"}, "resources": {"memory": "3g", "pids": 77, "cpus": 1.5}}|}
  in
  let check what expected k = Alcotest.check strings what expected (given c k) in
  check "no capability" [ "all" ] "--cap-drop";
  check "but agentd's two" [ "SETUID,SETGID" ] "--cap-add";
  check "nor more later; its own cgroup writable" [ "no-new-privileges"; "unmask=/sys/fs/cgroup" ] "--security-opt";
  check "agentd is root" [ "0" ] "--user";
  check "memory" [ "3g" ] "--memory";
  check "processes" [ "77" ] "--pids-limit";
  check "processors" [ "1.5" ] "--cpus";
  check "the log's driver" [ "k8s-file" ] "--log-driver";
  check "the log's size" [ "max-size=16mb" ] "--log-opt";
  check "its own network alone" [ c.name ^ "-net" ] "--network";
  check "agentd's port, on the loopback" [ "127.0.0.1::8787" ] "--publish";
  check "its volumes, and no directory of the host's"
    [ c.name ^ "-workspace:/workspace"; c.name ^ "-claude:/home/agent/.claude" ]
    "--volume";
  check "its environment" [ "A=b" ] "--env";
  check "the image's entrypoint" [] "--entrypoint";
  (* An option that is new here is looked at: this list is all of them. *)
  Alcotest.check strings "the options"
    [
      "--cap-add"; "--cap-drop"; "--cpus"; "--detach"; "--env"; "--init"; "--label"; "--log-driver"; "--log-opt";
      "--memory"; "--name"; "--network"; "--pids-limit"; "--publish"; "--secret"; "--security-opt"; "--user"; "--volume";
    ]
    (List.sort_uniq compare (List.map fst c.options));
  Alcotest.(check bool) "its network has no way out" true
    (List.exists
       (fun (k : Standin_state.command) ->
         match k.args with
         | "network" :: "create" :: "--internal" :: rest -> List.nth rest (List.length rest - 1) = c.name ^ "-net"
         | _ -> false)
       (commands t))

let test_relay () =
  run @@ fun t ->
  let _, c = created t "relay" {|{"agent": "mock", "mode": "relay"}|} in
  Alcotest.check strings "no port" [] (given c "--publish");
  Alcotest.check strings "agentd" [ "agentd" ] (given c "--entrypoint");
  Alcotest.(check string) "relay" "relay" (List.hd c.command)

(* The proxy's container reaches outside: what it may do is little too. *)
let test_proxy () =
  run @@ fun t ->
  let _ = created t "behind-it" {|{"agent": "mock"}|} in
  let p = Policy.proxy_name t.ctx in
  let c = List.find (fun (c : Standin_state.container) -> c.name = p) (state t).containers in
  let check what expected k = Alcotest.check strings what expected (given c k) in
  check "no capability" [ "all" ] "--cap-drop";
  check "none added" [] "--cap-add";
  check "nor more later" [ "no-new-privileges" ] "--security-opt";
  check "its files are read-only" [ "" ] "--read-only";
  check "no port" [] "--publish";
  check "its directory, read-only" [ Policy.egress_dir t.ctx ^ ":/etc/abscind-egress:ro" ] "--volume";
  Alcotest.(check bool) "attached to the sandbox's network" true
    (List.mem ((name_of "behind-it" :> string) ^ "-net") c.networks)

(* --- Secrets -------------------------------------------------------------- *)

(* Values that nothing holds by chance. *)
let oauth = "sk-ant-oat01-REAL-Qm7Zt4"
let api_key = "sk-ant-api03-REAL-Vx2Lp9"
let in_env = "value-in-env-Hn5Rk1"
let in_file = "value-in-file-Yd8Wc3"

let files t =
  let rec walk path =
    match Unix.lstat path with
    | { Unix.st_kind = S_DIR; _ } ->
        List.concat_map (fun f -> walk (Filename.concat path f)) (Array.to_list (Sys.readdir path))
    | { st_perm; _ } -> [ (path, st_perm, In_channel.with_open_bin path In_channel.input_all) ]
  in
  walk t.ctx.state_dir

(* Where [value] is: the commands whose stdin has it, by what they make, and
   the files. In no command's arguments, ever: every process of this machine
   can read those, and labels are in them. *)
let check_secret t what value ~stdin ~in_files =
  let cs = commands t in
  List.iter
    (fun (c : Standin_state.command) ->
      if List.exists (fun a -> contains a value) c.args then
        Alcotest.failf "%s is in the arguments of podman %s" what (List.hd c.args))
    cs;
  Alcotest.(check (slist string compare))
    (what ^ ": given on stdin to") stdin
    (List.filter_map
       (fun (c : Standin_state.command) ->
         if contains c.stdin value then Some (String.concat " " (List.filteri (fun i _ -> i < 3) c.args)) else None)
       cs);
  Alcotest.(check (slist string compare))
    (what ^ ": in the files") in_files
    (List.filter_map
       (fun (path, perm, text) ->
         if contains text value then (
           Alcotest.(check int) (path ^ " is control's alone") 0o600 perm;
           Some (Filename.basename path))
         else None)
       (files t))

let test_secrets () =
  run @@ fun t ->
  (* The first from control's own environment, as in a spec's "from". *)
  Unix.putenv "CLAUDE_CODE_OAUTH_TOKEN" oauth;
  let record, c =
    created t "with-secrets"
      (Printf.sprintf
         {|{"agent": "claude", "model": "opus", "env": {"PLAIN": "x"},
            "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"from": "control"}, "IN_ENV": {"value": %S}, "IN_FILE": {"value": %S, "as": "file"}}}|}
         in_env in_file)
  in
  let secret v = Printf.sprintf "secret create %s-%s" c.name v in
  (* Control keeps it: the sandbox has a placeholder, the proxy the real one. *)
  check_secret t "the credential kept" oauth ~stdin:[] ~in_files:[ "egress-credential"; "policy.json" ];
  check_secret t "a secret variable" in_env ~stdin:[ secret "secret-IN_ENV" ] ~in_files:[];
  check_secret t "a secret file" in_file ~stdin:[ secret "secret-IN_FILE" ] ~in_files:[];
  check_secret t "control's token" token ~stdin:[] ~in_files:[];
  let file f = String.trim (In_channel.with_open_bin f In_channel.input_all) in
  let name = name_of "with-secrets" in
  check_secret t "agentd's token" (file (Sandbox.token_file t.ctx name)) ~stdin:[ secret "token" ] ~in_files:[ "token" ];
  check_secret t "its token for the proxy"
    (file (Policy.proxy_token_file t.ctx name))
    ~stdin:(List.map (fun v -> secret ("proxy-" ^ v)) Spec.proxy_vars)
    ~in_files:[ Filename.basename (Policy.proxy_token_file t.ctx name); "policy.json" ];
  let placeholder =
    List.find_map
      (fun (k : Standin_state.command) ->
        if k.args = [ "secret"; "create"; c.name ^ "-secret-CLAUDE_CODE_OAUTH_TOKEN"; "-" ] then Some k.stdin else None)
      (commands t)
  in
  Alcotest.(check bool) "a placeholder of its shape" true
    (match placeholder with Some p -> String.starts_with ~prefix:"sk-ant-oat01-" p && String.length p > 60 | None -> false);
  (* What anyone with the token reads. *)
  let shown =
    Yojson.Safe.to_string record
    ^ (request t "GET" "/v1/sandboxes").body ^ (request t "GET" "/v1/info").body ^ (request t "GET" "/v1/volumes").body
  in
  List.iter (fun v -> Alcotest.(check bool) "not in the answers" false (contains shown v)) [ oauth; in_env; in_file; token ];
  (* Gone with the sandbox. *)
  Alcotest.(check int) "deleted" 204 (request t "DELETE" ("/v1/sandboxes/" ^ c.name)).status;
  Alcotest.check strings "no secret is left" [] (state t).secrets;
  List.iter
    (fun (path, _, text) -> if contains text oauth then Alcotest.failf "the credential is still in %s" path)
    (files t)

(* One that the proxy cannot set goes into the sandbox, and only there. *)
let test_api_key () =
  run @@ fun t ->
  let _, c =
    created t "with-a-key" (Printf.sprintf {|{"agent": "claude", "secrets": {"ANTHROPIC_API_KEY": {"value": %S}}}|} api_key)
  in
  check_secret t "an API key" api_key
    ~stdin:[ Printf.sprintf "secret create %s-secret-ANTHROPIC_API_KEY" c.name ]
    ~in_files:[]

(* A spec that names no credential gets none of control's. *)
let test_no_credential () =
  run @@ fun t ->
  Unix.putenv "CLAUDE_CODE_OAUTH_TOKEN" oauth;
  Unix.putenv "ANTHROPIC_API_KEY" api_key;
  let _, c = created t "without" {|{"agent": "claude"}|} in
  check_secret t "the OAuth token" oauth ~stdin:[] ~in_files:[];
  check_secret t "the API key" api_key ~stdin:[] ~in_files:[];
  Alcotest.(check bool) "no secret for it" false
    (List.exists (fun s -> contains s "-secret-") (given c "--secret"))

(* --- The policy ----------------------------------------------------------- *)

let policy t =
  match Egress_policy.read_policy (json (In_channel.with_open_bin (Policy.egress_dir t.ctx ^ "/policy.json") In_channel.input_all)) with
  | Ok { policy; dropped = []; _ } -> policy
  | Ok _ -> Alcotest.fail "the proxy would drop an entry"
  | Error e -> Alcotest.fail e

let entry t key = List.find_opt (fun (s : Egress_policy.sandbox) -> s.name = (name_of key :> string)) (policy t).sandboxes
let kinds key = match Problems.problems_json (name_of key) with `List l -> List.filter_map (Helpers.string_member "kind") l | _ -> []

(* Files as control writes them for a sandbox; [None]: not there. *)
let write t key ?(token = Some "T0ken") ?(allow = Some "") ?terminate ?credential () =
  let name = name_of key in
  Helpers.mkdir_p (Sandbox.sandbox_dir t.ctx name) 0o700;
  List.iter
    (fun (file, text) -> Option.iter (fun x -> Result.get_ok (Files.write_private (file t.ctx name) x)) text)
    [
      (Policy.proxy_token_file, token); (Policy.egress_allow_file, allow); (Policy.egress_terminate_file, terminate);
      (Policy.egress_credential_file, credential);
    ]

let test_policy () =
  run @@ fun t ->
  let patterns (s : Egress_policy.sandbox) = List.map Egress_policy.pattern_to_string s.allow in
  let credential = {|{"header": "authorization", "value": "Bearer REAL"}|} in
  write t "open-hosts" ~token:(Some "A-token\n") ~allow:(Some "example.com\n*.example.org:8443") ();
  write t "kept" ~allow:(Some "api.anthropic.com") ~terminate:"api.anthropic.com" ~credential ();
  (* Each with one thing wrong: left out, and it says why. *)
  let wrong =
    [
      ("no-token-text", "proxy-token-lost", fun k -> write t k ~token:(Some " \n") ());
      ("bad-host", "egress-policy-invalid", fun k -> write t k ~allow:(Some "example.com\nhttp://example.org/") ());
      ("an-address", "egress-policy-invalid", fun k -> write t k ~allow:(Some "192.0.2.1") ());
      ("bad-terminate", "egress-policy-invalid", fun k -> write t k ~allow:(Some "example.com") ~terminate:"*.example.com" ());
      ("credential-not-json", "egress-policy-invalid",
       fun k -> write t k ~allow:(Some "api.anthropic.com") ~terminate:"api.anthropic.com" ~credential:"Bearer REAL" ());
      ("credential-half", "egress-policy-invalid",
       fun k -> write t k ~allow:(Some "api.anthropic.com") ~terminate:"api.anthropic.com" ~credential:{|{"header": "x"}|} ());
      ("credential-splits", "egress-policy-invalid",
       fun k ->
         write t k ~allow:(Some "api.anthropic.com") ~terminate:"api.anthropic.com"
           ~credential:{|{"header": "authorization", "value": "Bearer REAL\r\nx-other: 1"}|} ());
    ]
  in
  List.iter (fun (k, _, f) -> f k) wrong;
  (* Being created: not all its files are there yet. Nothing to say. *)
  write t "unfinished" ~allow:None ();
  Alcotest.(check (result unit string)) "written" (Ok ()) (Policy.write_policy t.ctx);
  (* The proxy, whose root is no one's outside its container, reads it. *)
  Alcotest.(check int) "its mode" 0o600 (Unix.stat (Policy.egress_dir t.ctx ^ "/policy.json")).st_perm;
  Alcotest.(check (list string)) "this machine's addresses" [ "127.0.0.1"; "192.0.2.7" ]
    (List.sort compare (List.map (fun a -> Format.asprintf "%a" Eio.Net.Ipaddr.pp a) (policy t).deny_addresses));
  Alcotest.(check (slist string compare))
    "the sandboxes in it"
    (List.map (fun k -> (name_of k :> string)) [ "open-hosts"; "kept" ])
    (List.map (fun (s : Egress_policy.sandbox) -> s.name) (policy t).sandboxes);
  let o = Option.get (entry t "open-hosts") and k = Option.get (entry t "kept") in
  Alcotest.(check string) "its token" "A-token" o.token;
  Alcotest.check strings "its hosts" [ "example.com"; "*.example.org:8443" ] (patterns o);
  Alcotest.check strings "none terminated" [] o.terminate;
  Alcotest.(check (option (pair string string))) "no credential" None o.credential;
  Alcotest.check strings "the model's, terminated" [ "api.anthropic.com" ] k.terminate;
  Alcotest.(check (option (pair string string))) "with the credential" (Some ("authorization", "Bearer REAL")) k.credential;
  List.iter
    (fun (key, kind, _) ->
      Alcotest.check strings (key ^ " says why") [ kind ] (kinds key);
      Alcotest.(check bool) "without the credential" false
        (contains (Yojson.Safe.to_string (Problems.problems_json (name_of key))) "REAL"))
    wrong;
  List.iter (fun key -> Alcotest.check strings (key ^ " has no problem") [] (kinds key)) [ "open-hosts"; "kept"; "unfinished" ];
  (* Put right, it is in, and the problem goes. *)
  write t "bad-host" ~allow:(Some "example.com") ();
  Alcotest.(check (result unit string)) "again" (Ok ()) (Policy.write_policy t.ctx);
  Alcotest.(check bool) "now in it" true (entry t "bad-host" <> None);
  Alcotest.check strings "no problem" [] (kinds "bad-host")

(* Each from a spec, through the files, to what the proxy reads. *)
let test_policy_of_spec () =
  run @@ fun t ->
  Unix.putenv "CLAUDE_CODE_OAUTH_TOKEN" oauth;
  let _ = created t "p-mock" {|{"agent": "mock"}|} in
  let _ = created t "p-claude" {|{"agent": "claude", "egress": {"allow": ["example.com"]}, "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"from": "control"}}}|} in
  let _ = created t "p-key" (Printf.sprintf {|{"agent": "claude", "secrets": {"ANTHROPIC_API_KEY": {"value": %S}}}|} api_key) in
  let e key = Option.get (entry t key) in
  let allow key = List.map Egress_policy.pattern_to_string (e key).allow in
  Alcotest.check strings "the mock reaches nothing" [] (allow "p-mock");
  Alcotest.check strings "Claude its model and the spec's" [ "api.anthropic.com"; "example.com" ] (allow "p-claude");
  Alcotest.check strings "through the proxy" [ "api.anthropic.com" ] (e "p-claude").terminate;
  Alcotest.(check (option (pair string string))) "with control's credential" (Some ("authorization", "Bearer " ^ oauth)) (e "p-claude").credential;
  Alcotest.check strings "not with a key of its own" [] (e "p-key").terminate;
  Alcotest.(check (option (pair string string))) "nor a credential" None (e "p-key").credential;
  Alcotest.(check int) "each its own token" 3
    (List.length (List.sort_uniq compare (List.map (fun (s : Egress_policy.sandbox) -> s.token) (policy t).sandboxes)));
  Alcotest.(check int) "deleted" 204 (request t "DELETE" ("/v1/sandboxes/" ^ (name_of "p-claude" :> string))).status;
  Alcotest.(check bool) "and out of the policy" true (entry t "p-claude" = None)

(* --- The record ----------------------------------------------------------- *)

let test_record () =
  run @@ fun t ->
  let key = "a/record" in
  let name = name_of key in
  let base =
    [
      ("Id", `String "0123"); ("Names", `List [ `String (name :> string) ]); ("State", `String "running");
      ("Status", `String "Up 2 minutes"); ("Image", `String "localhost/i"); ("ExitCode", `Int 0); ("Created", `Int 1796762370);
      ("Labels", `Assoc [ ("abscind.key", `String key); ("abscind.creation", `String "c1"); ("team", `String "x") ]);
    ]
  in
  let with_ l = `Assoc (l @ List.filter (fun (k, _) -> not (List.mem_assoc k l)) base) in
  let without k = `Assoc (List.remove_assoc k base) in
  let parse c = Sandbox.parse_container t.ctx c in
  let get c = match parse c with Ok (Some s) -> s | Ok None -> Alcotest.fail "not ours" | Error e -> Alcotest.fail e in
  let state_of c = Sandbox.state_text (get c).state in
  let s = get (`Assoc base) in
  Alcotest.(check (option string)) "its key" (Some key) s.key;
  Alcotest.(check (list (pair string string))) "the client's labels alone" [ ("team", "x") ] s.labels;
  Alcotest.(check string) "running" "running" (Sandbox.state_text s.state);
  Alcotest.(check (option int)) "no exit status while it runs" None s.exit_status;
  (* Two containers without an Id would be the same one. *)
  Alcotest.(check bool) "no Id" true (Result.is_error (parse (without "Id")));
  Alcotest.(check bool) "an Id that is no string" true (Result.is_error (parse (with_ [ ("Id", `Int 1) ])));
  List.iter
    (fun (what, names) -> Alcotest.(check bool) what true (parse (with_ [ ("Names", names) ]) = Ok None))
    [
      ("another's name", `List [ `String "postgres" ]); ("the proxy's", `List [ `String (Policy.proxy_name t.ctx) ]);
      ("no name", `List []); ("null", `Null);
    ];
  List.iter
    (fun (podman, ours) -> Alcotest.(check string) podman ours (state_of (with_ [ ("State", `String podman) ])))
    [
      ("paused", "paused"); ("exited", "exited"); ("stopped", "exited"); ("stopping", "exited"); ("removing", "deleting");
      (* Nobody is creating it: it will not start by itself. *)
      ("created", "exited"); ("a-new-one", "a-new-one");
    ];
  let exited = with_ [ ("State", `String "exited"); ("ExitCode", `Int 137) ] in
  Alcotest.(check (option int)) "its exit status" (Some 137) (get exited).exit_status;
  (* Set aside: shown unless it runs. *)
  Helpers.mkdir_p (Sandbox.sandbox_dir t.ctx name) 0o700;
  Result.get_ok (Files.write_private (Sandbox.suspended_file t.ctx name) "stop");
  Alcotest.(check bool) "set aside" true ((get exited).suspended = Some Stop);
  Alcotest.(check bool) "not while it runs" true ((get (`Assoc base)).suspended = None);
  (* A start that did not finish, whatever Podman says. *)
  Result.get_ok (Sandbox.write_starting t.ctx name (Create "c1"));
  Alcotest.(check string) "half made" "exited" (state_of (`Assoc base));
  Alcotest.(check (option int)) "without an exit status" None (get exited).exit_status;
  Result.get_ok (Sandbox.write_starting t.ctx name (Create "another"));
  Alcotest.(check string) "our file, another's container" "running" (state_of (`Assoc base));
  Result.get_ok (Sandbox.write_starting t.ctx name Resume);
  Alcotest.(check string) "half resumed" "exited" (state_of (`Assoc base));
  Hashtbl.replace t.ctx.creating name ();
  Alcotest.(check string) "being created" "creating" (state_of (`Assoc base))

(* --- What Podman cannot say (zrsqh4hn) ------------------------------------ *)

let rule t which how = change t (fun s -> { s with rules = [ { which = Words which; how; deaf = false } ] })
let well t = change t (fun s -> { s with rules = [] })

let test_exists () =
  run @@ fun t ->
  ignore (created t "there" {|{"agent": "mock"}|});
  let volume = (name_of "there" :> string) ^ "-workspace" in
  let there = [ (`Image, t.ctx.proxy_image); (`Network, Policy.proxy_out_network t.ctx); (`Volume, volume) ] in
  let is what expected name_of_it =
    List.iter
      (fun (kind, name) ->
        let said = match Podman.exists t.ctx kind (name_of_it name) with Ok true -> "yes" | Ok false -> "no" | Error _ -> "error" in
        Alcotest.(check string) (what ^ ": " ^ name) expected said)
      there
  in
  let absent _ = "none-such" in
  is "there" "yes" Fun.id;
  is "not there" "no" absent;
  rule t " exists " (Warn "time=\"…\" level=warning msg=\"something\"");
  is "there, with a warning" "yes" Fun.id;
  is "not there, with a warning" "no" absent;
  rule t " exists " (Fail "broken");
  is "an error" "error" Fun.id;
  is "an error, for one that is not there" "error" absent;
  rule t " exists " (Fail "");
  is "an error without a word" "error" absent

let test_image_unknown () =
  run @@ fun t ->
  let spec = json {|{"agent": "mock"}|} in
  rule t "image exists" (Fail "broken");
  let a = put t "k" spec in
  Alcotest.(check int) "not the client's mistake" 500 a.status;
  Alcotest.(check bool) "in Podman's words" true (contains a.body "broken" && not (contains a.body "not found"));
  let info = json (request t "GET" "/v1/info").body in
  let exists j = Yojson.Safe.to_string (member "imageExists" j) in
  Alcotest.(check (pair string string)) "info does not know" ("null", "null") (exists info, exists (member "proxy" info));
  well t;
  let info = json (request t "GET" "/v1/info").body in
  Alcotest.(check (pair string string)) "info knows" ("true", "true") (exists info, exists (member "proxy" info));
  Alcotest.(check int) "then it is made" 201 (put t "k" spec).status;
  change t (fun s -> { s with images = [] });
  Alcotest.(check int) "an image that is not there is" 400 (put t "other" spec).status;
  Alcotest.(check string) "info knows that too" "false" (exists (json (request t "GET" "/v1/info").body))

let test_volumes_unknown () =
  run @@ fun t ->
  let spec = {|{"agent": "mock"}|} in
  let reused r = Yojson.Safe.to_string (member "volumesReused" r) in
  let r, c = created t "k" spec in
  Alcotest.(check string) "new" "false" (reused r);
  Alcotest.(check int) "deleted" 204 (request t "DELETE" ("/v1/sandboxes/" ^ c.name ^ "?keepVolume=1")).status;
  let volumes () = List.sort compare (List.map (fun (v : Standin_state.volume) -> v.volume) (state t).volumes) in
  let kept = volumes () in
  Alcotest.(check int) "kept" 2 (List.length kept);
  rule t "volume exists" (Fail "broken");
  let a = put t "k" (json spec) in
  Alcotest.(check int) "not made on a guess" 500 a.status;
  Alcotest.(check bool) "in Podman's words" true (contains a.body "broken");
  Alcotest.check strings "they are still there" kept (volumes ());
  well t;
  Alcotest.(check string) "and said to be" "true" (reused (fst (created t "k" spec)))

(* --- Paused by hand (vx0sdc67) -------------------------------------------- *)

let test_paused_by_hand () =
  run @@ fun t ->
  let _, c = created t "k" {|{"agent": "mock"}|} in
  let name = name_of "k" in
  let set_state state =
    change t (fun s ->
        { s with containers = List.map (fun (x : Standin_state.container) -> if x.id = c.id then { x with state } else x) s.containers })
  in
  let post what = request t ~headers:json_headers "POST" ("/v1/sandboxes/" ^ c.name ^ "/" ^ what) in
  let is what (a : answer) state suspended =
    Alcotest.(check int) what 200 a.status;
    let r = json a.body in
    Alcotest.(check (pair string string)) what (state, suspended)
      (Yojson.Safe.to_string (member "state" r), Yojson.Safe.to_string (member "suspended" r))
  in
  set_state "paused";
  forget t;
  is "set aside as it is" (post "suspend?mode=pause") {|"paused"|} {|"pause"|};
  Alcotest.(check bool) "not paused again" true
    (List.for_all (fun (k : Standin_state.command) -> List.hd k.args <> "pause") (commands t));
  is "and again" (post "suspend?mode=pause") {|"paused"|} {|"pause"|};
  is "resumed" (post "resume") {|"running"|} "null";
  (* Its agentd was not seen ready: it is not a sandbox that only waits. *)
  set_state "paused";
  Result.get_ok (Sandbox.write_starting t.ctx name Resume);
  Alcotest.(check int) "not after a resume that did not finish" 409 (post "suspend?mode=pause").status;
  Result.get_ok (Sandbox.remove_starting t.ctx name);
  set_state "exited";
  Alcotest.(check int) "nor one that is stopped" 409 (post "suspend?mode=pause").status

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "creation"
    [
      ("the container", [ case "its command" test_container; case "relay mode" test_relay; case "the proxy's" test_proxy ]);
      ("secrets", [ case "where each goes" test_secrets; case "a key the proxy cannot set" test_api_key; case "none asked for" test_no_credential ]);
      ("the policy", [ case "from the files" test_policy; case "from specs" test_policy_of_spec ]);
      ("the record", [ case "from podman ps" test_record ]);
      ("a suspension", [ case "paused by hand" test_paused_by_hand ]);
      ( "what Podman cannot say",
        [ case "whether one exists" test_exists; case "the image" test_image_unknown; case "kept volumes" test_volumes_unknown ] );
    ]
