(* Sandbox specifications: validation, keys and fingerprints. *)

let name_of_key key = (Spec.Name.of_key key :> string)
let parse s = Spec.of_json (Yojson.Safe.from_string s)

let ok s =
  match parse s with Ok t -> t | Error e -> Alcotest.failf "%s: unexpected error %s" s e

let error s =
  match parse s with
  | Ok _ -> Alcotest.failf "%s: accepted" s
  | Error e -> e

let contains e sub =
  let n = String.length sub in
  let rec at i = i + n <= String.length e && (String.sub e i n = sub || at (i + 1)) in
  at 0

let check_error s sub =
  let e = error s in
  if not (contains e sub) then Alcotest.failf "%s: error %S lacks %S" s e sub

let defaults () =
  let t = ok "{}" in
  Alcotest.(check string) "agent" "claude" t.agent;
  Alcotest.(check string) "memory" "4g" t.memory;
  Alcotest.(check int) "pids" 1024 t.pids;
  Alcotest.(check (option string)) "image" None t.image;
  Alcotest.(check (option int)) "lifetime" None t.max_lifetime;
  Alcotest.(check bool) "mode" true (t.mode = Spec.Http);
  Alcotest.(check bool) "relay" true ((ok {|{"mode": "relay"}|}).mode = Spec.Relay);
  List.iter
    (fun m -> Alcotest.(check bool) (Spec.mode_text m) true (Spec.mode_of_text (Spec.mode_text m) = Some m))
    [ Spec.Http; Relay ];
  check_error {|{"mode": "stdio"}|} "mode"

let full () =
  let t =
    ok
      {|{"image": "localhost/abscind-agent@sha256:972e", "agent": "mock",
         "placement": "local",
         "labels": {"coalesce.task": "7w52zsb7", "coalesce.project": "p"},
         "env": {"GIT_AUTHOR_NAME": "claude"},
         "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "s3cret"},
                     "KEY": {"value": "k", "as": "file"}},
         "resources": {"memory": "512m", "cpus": 1.5, "pids": 256},
         "maxLifetime": "P1DT2H30M"}|}
  in
  Alcotest.(check (list (pair string string)))
    "labels sorted"
    [ ("coalesce.project", "p"); ("coalesce.task", "7w52zsb7") ]
    t.labels;
  Alcotest.(check (option (float 0.))) "cpus" (Some 1.5) t.cpus;
  Alcotest.(check (option int)) "lifetime" (Some ((86400 + 7200) + 1800)) t.max_lifetime;
  Alcotest.(check bool) "file secret" true
    ((List.assoc "KEY" t.secrets).mode = Spec.File);
  let t = ok {|{"secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"from": "control"}}}|} in
  Alcotest.(check bool) "from control" true
    ((List.assoc "CLAUDE_CODE_OAUTH_TOKEN" t.secrets).source = Spec.From_control)

let rejected () =
  check_error {|{"agent": "gpt"}|} "agent";
  check_error {|{"colour": 1}|} "unknown field";
  check_error {|{"volume": {}}|} "not supported";
  check_error {|{"placement": "server"}|} "placement";
  check_error {|{"image": "--privileged"}|} "image";
  check_error {|{"image": "a b"}|} "image";
  check_error {|{"labels": {"abscind.key": "x"}}|} "reserved";
  check_error {|{"labels": {"-x": "y"}}|} "label key";
  check_error {|{"labels": {"a": "line\nbreak"}}|} "control characters";
  (* C7: Yojson passes a JSON string's bytes on as they are. *)
  check_error "{\"labels\": {\"a\": \"caf\xe9\"}}" "labels.a: control characters, or not UTF-8";
  check_error "{\"env\": {\"A\": \"\xc0\xaf\"}}" "env.A: control characters, or not UTF-8";
  Alcotest.(check (list (pair string string))) "a UTF-8 label" [ ("a", "caf\xc3\xa9") ]
    (ok "{\"labels\": {\"a\": \"caf\xc3\xa9\"}}").labels;
  check_error {|{"labels": {"a": 1}}|} "string";
  check_error {|{"env": {"1A": "x"}}|} "variable name";
  check_error {|{"env": {"A=B": "x"}}|} "variable name";
  check_error {|{"secrets": {"A": {"value": ""}}}|} "non-empty";
  check_error {|{"secrets": {"A": {"value": "x", "as": "argv"}}}|} "as";
  check_error {|{"secrets": {"A": {"from": "vault"}}}|} "control";
  check_error {|{"secrets": {"A": {"value": "x", "from": "control"}}}|} "not both";
  check_error {|{"env": {"A": "x"}, "secrets": {"A": {"value": "y"}}}|} "both";
  check_error {|{"resources": {"memory": "lots"}}|} "memory";
  check_error {|{"resources": {"memory": "-1"}}|} "memory";
  check_error {|{"resources": {"pids": 1}}|} "pids";
  check_error {|{"resources": {"cpus": 0}}|} "cpus";
  check_error {|{"maxLifetime": "24h"}|} "maxLifetime";
  check_error {|{"maxLifetime": "PT"}|} "maxLifetime";
  check_error {|{"maxLifetime": "P1H"}|} "maxLifetime";
  check_error {|[]|} "object"

let durations () =
  let d = Spec.parse_duration in
  Alcotest.(check (option int)) "PT24H" (Some 86400) (d "PT24H");
  Alcotest.(check (option int)) "P2D" (Some 172800) (d "P2D");
  Alcotest.(check (option int)) "PT90S" (Some 90) (d "PT90S");
  Alcotest.(check (option int)) "PT1H1M1S" (Some 3661) (d "PT1H1M1S");
  Alcotest.(check (option int)) "P" None (d "P");
  Alcotest.(check (option int)) "PT1D" None (d "PT1D");
  Alcotest.(check (option int)) "P1" None (d "P1");
  Alcotest.(check (option int)) "PT1HX" None (d "PT1HX")

(* C7, over the whole spec: every string a spec holds may be given bytes
   that are not UTF-8; either it is refused, with a message that is text
   (Spec quotes with %S), or every string the parsed spec holds is text.
   A secret's value is the one exception, and the test says so: it is
   never shown back (a Podman secret, or control's credential header). *)
let not_utf_8_anywhere () =
  let strings (t : Spec.t) =
    Option.to_list t.image @ [ t.agent; t.memory ] @ Option.to_list t.model @ Spec.egress_allow_text t
    @ List.concat_map (fun (k, v) -> [ k; v ]) (t.labels @ t.env)
    @ List.map fst t.secrets
  in
  let positions =
    [
      {|{"labels": {"a": "X"}}|}; {|{"labels": {"X": "a"}}|}; {|{"env": {"A": "X"}}|}; {|{"env": {"X": "a"}}|};
      {|{"model": "X"}|}; {|{"image": "X"}|}; {|{"agent": "X"}|}; {|{"mode": "X"}|}; {|{"placement": "X"}|};
      {|{"maxLifetime": "X"}|}; {|{"resources": {"memory": "X"}}|}; {|{"resources": {"X": 1}}|};
      {|{"egress": {"allow": ["X"]}}|}; {|{"egress": {"require": "X"}}|}; {|{"egress": {"X": 1}}|};
      {|{"secrets": {"X": {"value": "v"}}}|}; {|{"secrets": {"A": {"from": "X"}}}|};
      {|{"secrets": {"A": {"value": "v", "as": "X"}}}|}; {|{"secrets": {"A": {"X": "v"}}}|}; {|{"X": 1}|};
    ]
  in
  let replace template x =
    let i = String.index template 'X' in
    String.sub template 0 i ^ x ^ String.sub template (i + 1) (String.length template - i - 1)
  in
  (* Every failure at once, so that a failure says which fields. *)
  let failures =
    List.concat_map
      (fun template ->
        List.filter_map
          (fun x ->
            let text = replace template x in
            match parse text with
            | Error e when String.is_valid_utf_8 e -> None
            | Error _ -> Some (Printf.sprintf "%S: an error that is not text" text)
            | Ok t -> (
                match List.find_opt (fun s -> not (String.is_valid_utf_8 s)) (strings t) with
                | None -> None
                | Some s -> Some (Printf.sprintf "%S: accepted, holding %S" text s)))
          [ "\xff"; "a\xffb"; "caf\xe9"; "\xc0\xaf" ])
      positions
  in
  if failures <> [] then Alcotest.failf "%s" (String.concat "\n" failures);
  (* The exception: a secret's value keeps its bytes. *)
  match (ok "{\"secrets\": {\"A\": {\"value\": \"\xff\"}}}").secrets with
  | [ ("A", { source = Value "\xff"; _ }) ] -> ()
  | _ -> Alcotest.fail "a secret's value: not kept as given"

let keys () =
  let n = name_of_key "proj/7w52zsb7" in
  Alcotest.(check int) "length" (8 + 16) (String.length n);
  Alcotest.(check string) "stable" n (name_of_key "proj/7w52zsb7");
  Alcotest.(check bool) "distinct" true (n <> name_of_key "proj/7w52zsb8");
  Alcotest.(check bool) "valid" true (Spec.valid_key "proj/task with spaces");
  Alcotest.(check bool) "empty" false (Spec.valid_key "");
  Alcotest.(check bool) "control" false (Spec.valid_key "a\nb");
  Alcotest.(check bool) "long" false (Spec.valid_key (String.make 257 'a'));
  (* C7: UTF-8 only. *)
  Alcotest.(check bool) "UTF-8" true (Spec.valid_key "proj/caf\xc3\xa9 \xf0\x9f\x90\xab");
  List.iter
    (fun (what, k) -> Alcotest.(check bool) what false (Spec.valid_key ("proj/" ^ k)))
    [
      ("a lone byte", "\xff");
      ("a continuation byte alone", "\x80");
      ("an overlong /", "\xc0\xaf");
      ("a surrogate", "\xed\xa0\x80");
      ("a sequence cut short", "\xe2\x82");
      ("past U+10FFFF", "\xf4\x90\x80\x80");
    ]

(* S10: exactly the names name_of_key makes; nothing else, so that a
   request cannot name the proxy, or one of a sandbox's objects, to the
   routes that remove things. *)
let sandbox_names () =
  List.iter
    (fun k ->
      let n = name_of_key k in
      Alcotest.(check bool) ("a key's name is one: " ^ n) true (Spec.is_sandbox_name n))
    [ "proj/7w52zsb7"; ""; "a"; String.make 256 'z'; "check/1/x" ];
  let valid = name_of_key "proj/7w52zsb7" in
  List.iter
    (fun (what, s) -> Alcotest.(check bool) what false (Spec.is_sandbox_name s))
    [
      ("the proxy's name", "abscind-proxy-0123456789ab");
      ("a secret's", valid ^ "-secret-ANTHROPIC_API_KEY");
      ("a network's", valid ^ "-net");
      ("15 hex digits", String.sub valid 0 23);
      ("17 hex digits", valid ^ "0");
      ("uppercase hex", "abscind-0123456789ABCDEF");
      ("the prefix alone", "abscind-");
      ("a trailing newline", valid ^ "\n");
      ("another prefix", "abscinD-0123456789abcdef");
      ("a slash", "abscind-01234567/9abcdef");
      ("empty", "");
    ]

let fingerprints () =
  let fp s = Spec.fingerprint (ok s) in
  Alcotest.(check string) "field order is irrelevant"
    (fp {|{"labels": {"a": "1", "b": "2"}, "agent": "mock"}|})
    (fp {|{"agent": "mock", "labels": {"b": "2", "a": "1"}}|});
  Alcotest.(check string) "secret values are left out"
    (fp {|{"secrets": {"T": {"value": "one"}}}|})
    (fp {|{"secrets": {"T": {"value": "two"}}}|});
  Alcotest.(check bool) "secret modes count" true
    (fp {|{"secrets": {"T": {"value": "x"}}}|}
    <> fp {|{"secrets": {"T": {"value": "x", "as": "file"}}}|});
  Alcotest.(check bool) "labels count" true
    (fp {|{"labels": {"a": "1"}}|} <> fp {|{"labels": {"a": "2"}}|});
  Alcotest.(check bool) "the image counts" true
    (fp {|{"image": "a"}|} <> fp {|{"image": "b"}|});
  Alcotest.(check bool) "an absent image is not the default's name" true
    (fp {|{}|} <> fp {|{"image": "localhost/abscind-agent:latest"}|});
  Alcotest.(check bool) "a value is not a reference to control's" true
    (fp {|{"secrets": {"T": {"value": "x"}}}|} <> fp {|{"secrets": {"T": {"from": "control"}}}|});
  (* The mode counts, but the default is as if absent: sandboxes made
     before it existed keep their fingerprints. *)
  Alcotest.(check string) "mode http is the default" (fp {|{}|}) (fp {|{"mode": "http"}|});
  Alcotest.(check bool) "mode relay counts" true (fp {|{}|} <> fp {|{"mode": "relay"}|})

let egress () =
  let text s = Spec.egress_allow_text (ok s) in
  Alcotest.(check (list string)) "none" [] (text "{}");
  Alcotest.(check (list string)) "normalized, sorted, unique"
    [ "*.example.org:8443"; "api.example.com"; "registry.npmjs.org" ]
    (text {|{"egress": {"allow": ["registry.npmjs.org", "API.Example.com.", "api.example.com:443", "*.example.org:8443"]}}|});
  (* The fingerprints of sandboxes that exist: the same for ever, or a
     repeated PUT would conflict. Recorded at c31bdfa. *)
  Alcotest.(check string) "a recorded fingerprint, no list" "6dc98180698c7f822f407955068d26bb" (Spec.fingerprint (ok "{}"));
  Alcotest.(check string) "a recorded fingerprint, with a list" "e4fbd2b0730d2d505e2ceac7306b8ac2"
    (Spec.fingerprint
       (ok
          {|{"egress": {"allow": ["registry.npmjs.org", "API.Example.com.", "api.example.com:443", "*.example.org:8443", "example.org:80", "*.example.org"]}}|}));
  List.iter
    (fun h -> check_error (Printf.sprintf {|{"egress": {"allow": [%S]}}|} h) "egress.allow")
    [ "1.2.3.4"; "localhost"; "0x7f.1"; "example.123"; "a.com:0"; "a.com:x"; "[::1]:443"; "*"; "a b.com"; "-a.com" ];
  check_error {|{"egress": {"deny": []}}|} "unknown field";
  check_error {|{"egress": {"allow": "a.com"}}|} "egress.allow";
  check_error {|{"env": {"HTTPS_PROXY": "x"}}|} "control plane";
  check_error {|{"secrets": {"https_proxy": {"value": "x"}}}|} "control plane";
  (* Absent or empty, the fingerprint is the one sandboxes had before. *)
  Alcotest.(check string) "fingerprint unchanged" (Spec.fingerprint (ok "{}"))
    (Spec.fingerprint (ok {|{"egress": {"allow": []}}|}));
  Alcotest.(check bool) "a list counts" false
    (Spec.fingerprint (ok "{}") = Spec.fingerprint (ok {|{"egress": {"allow": ["a.com"]}}|}));
  (* egress.require: "allowlist" only; part of the fingerprint when set. *)
  Alcotest.(check bool) "require" true (ok {|{"egress": {"require": "allowlist"}}|}).egress_require;
  Alcotest.(check bool) "not required" false (ok "{}").egress_require;
  check_error {|{"egress": {"require": "hosts"}}|} "egress.require";
  Alcotest.(check string) "fingerprint unchanged without require" (Spec.fingerprint (ok "{}"))
    (Spec.fingerprint (ok {|{"egress": {"require": null}}|}));
  Alcotest.(check bool) "require counts" false
    (Spec.fingerprint (ok "{}") = Spec.fingerprint (ok {|{"egress": {"require": "allowlist"}}|}))

let model () =
  Alcotest.(check (option string)) "none" None (ok "{}").model;
  Alcotest.(check (option string)) "given" (Some "claude-opus-5-5") (ok {|{"model": "claude-opus-5-5"}|}).model;
  List.iter
    (fun m -> check_error (Printf.sprintf {|{"model": %s}|} m) "model")
    [ {|""|}; {|"--dangerously-skip-permissions"|}; {|"a b"|}; {|"x\ny"|}; "3" ];
  Alcotest.(check string) "fingerprint unchanged without" (Spec.fingerprint (ok "{}"))
    (Spec.fingerprint (ok {|{"model": null}|}));
  Alcotest.(check bool) "a model counts" false
    (Spec.fingerprint (ok "{}") = Spec.fingerprint (ok {|{"model": "haiku"}|}))

(* Each agent's image, and whether an image has the agent (jkh0k977). *)
let images () =
  let a name = Option.get (Agent.find name) in
  let image ?(set = []) name = Agent.image ~set (a name) in
  let str = Alcotest.string in
  Alcotest.(check bool) "one per agent" true (image "claude" <> image "vibe");
  Alcotest.check str "the mock's is Claude's" (image "claude") (image "mock");
  let set = [ ("claude", "localhost/c") ] in
  Alcotest.check str "set" "localhost/c" (image ~set "claude");
  Alcotest.check str "for the mock too" "localhost/c" (image ~set "mock");
  Alcotest.check str "not for Vibe" (image "vibe") (image ~set "vibe");
  Alcotest.check str "the mock's own" "localhost/m" (image ~set:(("mock", "localhost/m") :: set) "mock");
  let in_image ?(protocol = "2") label name = Agent.in_image ~protocol ~label (a name) in
  let has ?protocol label name = Result.get_ok (in_image ?protocol (Ok label) name) in
  Alcotest.(check bool) "named" true (has (Some "claude,mock") "claude");
  Alcotest.(check bool) "not named" false (has (Some "claude,mock") "vibe");
  Alcotest.(check bool) "spaces" true (has (Some "vibe, mock") "mock");
  Alcotest.(check bool) "a part of a name" false (has (Some "claudette") "claude");
  Alcotest.(check bool) "named, whatever the interface" true (has ~protocol:"3" (Some "claude,mock") "claude");
  Alcotest.(check bool) "unsaid, interface 2" true (has None "vibe");
  Alcotest.(check bool) "unsaid, the next" false (has ~protocol:"3" None "vibe");
  Alcotest.(check bool) "unsaid, 2.1" false (has ~protocol:"2.1" None "vibe");
  (* A label that could not be read is not an absent one, which is taken. *)
  Alcotest.(check (result bool string)) "unread" (Error "podman") (in_image (Error "podman") "vibe");
  Alcotest.(check (result bool string)) "unread, the next" (Error "podman") (in_image ~protocol:"3" (Error "podman") "vibe")

let () =
  Alcotest.run "spec"
    [
      ( "spec",
        [
          Alcotest.test_case "defaults" `Quick defaults;
          Alcotest.test_case "a full spec" `Quick full;
          Alcotest.test_case "rejected specs" `Quick rejected;
          Alcotest.test_case "durations" `Quick durations;
          Alcotest.test_case "keys" `Quick keys;
          Alcotest.test_case "no string but text, anywhere (C7)" `Quick not_utf_8_anywhere;
          Alcotest.test_case "sandbox names" `Quick sandbox_names;
          Alcotest.test_case "fingerprints" `Quick fingerprints;
          Alcotest.test_case "egress" `Quick egress;
          Alcotest.test_case "model" `Quick model;
          Alcotest.test_case "images" `Quick images;
        ] );
    ]
