(* Egress.of_spec (B2b): a table of specs with their exact label and
   reasons. It holds every egress.require refusal api_check makes (each
   such row says what api_check greps of it), the specs it accepts, and
   the cases api_check cannot reach (injection off, control without the
   credential). api_check keeps its own, end to end. *)

let oauth = "CLAUDE_CODE_OAUTH_TOKEN"
let api_key = "ANTHROPIC_API_KEY"
let mistral_key = "MISTRAL_API_KEY"

(* Secret values, distinct, so that the test can show none reaches a
   reason. *)
let secrets =
  [ "OAUTHSECRET1"; "APISECRET1"; "ENVSECRET1"; "GITSECRET1"; "CTLSECRET1"; "CTLSECRET2"; "MISTRALSECRET1" ]


type expected =
  | Label of string * string option  (** The label and the reasons, joined. *)
  | Spec_error of string  (** Spec.of_json refuses it, with this message. *)

type row = {
  name : string;
  injection : bool;
  held : (string * string) list;  (** Control's credentials ({"from": "control"}). *)
  spec : string;
  expected : expected;
}

let label t = Egress.label_text (Egress.label t)
let row ?(injection = true) ?(held = []) name spec expected = { name; injection; held; spec; expected }

(* Today's reasons, as sentences. *)
let holding vars =
  Printf.sprintf
    "the sandbox would hold the real %s (only the credential control keeps gets a placeholder): it could send it out \
     through any host it may reach"
    vars

let no_keepable_of keepable given =
  "the spec gives no credential control can keep out of the sandbox (only "
  ^ String.concat " or " keepable
  ^ ", as an environment variable"
  ^ (match given with None -> "" | Some g -> "; it gives " ^ g)
  ^ ")"

let no_keepable given = no_keepable_of [ oauth ] given

let reaches_host host p =
  Printf.sprintf "egress.allow's %s reaches the model API host %s, where any credential would work" p host

let reaches p = reaches_host "api.anthropic.com" p

let other_port_host host p =
  Printf.sprintf
    "egress.allow's %s names the model API host %s on a port other than 443: the egress proxy refuses it there, since \
     control's credential goes to 443 only; remove the entry"
    p host

let other_port p = other_port_host "api.anthropic.com" p

let injection_off = "control runs with --no-egress-injection: the credential goes into the sandbox"
let hosts reasons = Label ("hosts", Some (String.concat "; " reasons))
let allowlist = Label ("allowlist", None)
let not_a_pattern p = Spec_error (Printf.sprintf "egress.allow: %S is not host[:port] or *.domain[:port] (names only)" p)

let rows =
  [
    (* Accepted. *)
    row "claude, the OAuth token as a value (api_check: injected, allowlist)"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}}}|} allowlist;
    row "mock, no credential" {|{"agent": "mock"}|} allowlist;
    row "claude, the OAuth token from control" ~held:[ (oauth, "CTLSECRET1") ]
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"from": "control"}}}|} allowlist;
    row "mock, a host besides" {|{"agent": "mock", "egress": {"allow": ["example.com", "*.example.org:8443"]}}|} allowlist;
    row "mock, a secret that is no credential" {|{"agent": "mock", "secrets": {"GIT_TOKEN": {"value": "GITSECRET1"}}}|}
      allowlist;
    row "mock, injection off" ~injection:false {|{"agent": "mock"}|} allowlist;
    row "mock, the model host's parent domain" {|{"agent": "mock", "egress": {"allow": ["anthropic.com"]}}|} allowlist;
    row "mock, a name that ends like the model host" {|{"agent": "mock", "egress": {"allow": ["xapi.anthropic.com"]}}|}
      allowlist;
    (* A pattern that covers a terminated model host on 443 goes through
       the proxy's termination, whichever pattern let it in; but it also
       covers Anthropic's staging API (4tm76d9c), which is not terminated. *)
    row "claude kept, *.anthropic.com"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}}, "egress": {"allow": ["*.anthropic.com"]}}|}
      (hosts [ reaches_host "api-staging.anthropic.com" "*.anthropic.com" ]);
    row "claude kept, the model host and others but staging"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}}, "egress": {"allow": ["api.anthropic.com", "docs.anthropic.com", "mcp-proxy.anthropic.com"]}}|}
      allowlist;
    row "claude kept, the model host in capitals with a final dot"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}}, "egress": {"allow": ["API.Anthropic.COM."]}}|}
      allowlist;
    row "claude kept, the model host with :443 and without"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}}, "egress": {"allow": ["api.anthropic.com:443", "api.anthropic.com"]}}|}
      allowlist;
    row "vibe, the API key as a value"
      {|{"agent": "vibe", "secrets": {"MISTRAL_API_KEY": {"value": "MISTRALSECRET1"}}}|} allowlist;
    row "vibe, the API key from control" ~held:[ (mistral_key, "CTLSECRET1") ]
      {|{"agent": "vibe", "secrets": {"MISTRAL_API_KEY": {"from": "control"}}}|} allowlist;
    row "vibe kept, its own model host"
      {|{"agent": "vibe", "secrets": {"MISTRAL_API_KEY": {"value": "MISTRALSECRET1"}}, "egress": {"allow": ["api.mistral.ai"]}}|}
      allowlist;
    row "vibe kept, a Mistral host that serves no model"
      {|{"agent": "vibe", "secrets": {"MISTRAL_API_KEY": {"value": "MISTRALSECRET1"}}, "egress": {"allow": ["docs.mistral.ai"]}}|}
      allowlist;
    (* Mistral's other inference hosts (b09s0rj0): not terminated, so any
       credential works there. The first one reached is named. *)
    row "vibe kept, *.mistral.ai"
      {|{"agent": "vibe", "secrets": {"MISTRAL_API_KEY": {"value": "MISTRALSECRET1"}}, "egress": {"allow": ["*.mistral.ai"]}}|}
      (hosts [ reaches_host "api.eu.mistral.ai" "*.mistral.ai" ]);
    row "vibe kept, *.eu.mistral.ai"
      {|{"agent": "vibe", "secrets": {"MISTRAL_API_KEY": {"value": "MISTRALSECRET1"}}, "egress": {"allow": ["*.eu.mistral.ai"]}}|}
      (hosts [ reaches_host "api.eu.mistral.ai" "*.eu.mistral.ai" ]);
    row "vibe kept, api.us.mistral.ai"
      {|{"agent": "vibe", "secrets": {"MISTRAL_API_KEY": {"value": "MISTRALSECRET1"}}, "egress": {"allow": ["api.us.mistral.ai"]}}|}
      (hosts [ reaches_host "api.us.mistral.ai" "api.us.mistral.ai" ]);
    row "vibe kept, codestral.mistral.ai"
      {|{"agent": "vibe", "secrets": {"MISTRAL_API_KEY": {"value": "MISTRALSECRET1"}}, "egress": {"allow": ["codestral.mistral.ai"]}}|}
      (hosts [ reaches_host "codestral.mistral.ai" "codestral.mistral.ai" ]);
    row "claude kept, codestral.mistral.ai"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}}, "egress": {"allow": ["codestral.mistral.ai"]}}|}
      (hosts [ reaches_host "codestral.mistral.ai" "codestral.mistral.ai" ]);
    (* Refused by egress.require: the model API reached otherwise. *)
    row "claude, an API key (api_check: \"with an API key\", greps ANTHROPIC_API_KEY)"
      {|{"agent": "claude", "secrets": {"ANTHROPIC_API_KEY": {"value": "APISECRET1"}}, "egress": {"require": "allowlist"}}|}
      (hosts [ no_keepable (Some api_key); holding api_key ]);
    row "mock, *.anthropic.com (api_check: \"a model host in egress.allow\", greps api.anthropic.com)"
      {|{"agent": "mock", "egress": {"allow": ["*.anthropic.com"], "require": "allowlist"}}|}
      (hosts [ reaches "*.anthropic.com" ]);
    row "mock, the model host" {|{"agent": "mock", "egress": {"allow": ["api.anthropic.com"]}}|}
      (hosts [ reaches "api.anthropic.com" ]);
    row "mock, vibe's model host" {|{"agent": "mock", "egress": {"allow": ["api.mistral.ai"]}}|}
      (hosts [ reaches_host "api.mistral.ai" "api.mistral.ai" ]);
    row "mock, the model host in capitals with a final dot" {|{"agent": "mock", "egress": {"allow": ["API.Anthropic.COM."]}}|}
      (hosts [ reaches "api.anthropic.com" ]);
    (* Every pattern that reaches a model host is named, with one host. *)
    row "mock, two patterns reaching the model host"
      {|{"agent": "mock", "egress": {"allow": ["api.anthropic.com:8443", "*.anthropic.com"]}}|}
      (hosts [ reaches "*.anthropic.com"; reaches "api.anthropic.com:8443" ]);
    row "claude kept, patterns refused, reaching and harmless"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}}, "egress": {"allow": ["example.com", "codestral.mistral.ai", "api.anthropic.com:8443", "docs.anthropic.com"]}}|}
      (hosts [ other_port "api.anthropic.com:8443"; reaches_host "codestral.mistral.ai" "codestral.mistral.ai" ]);
    row "vibe kept, *.mistral.ai on 8443: a host it reaches, not the refused one"
      {|{"agent": "vibe", "secrets": {"MISTRAL_API_KEY": {"value": "MISTRALSECRET1"}}, "egress": {"allow": ["*.mistral.ai:8443"]}}|}
      (hosts [ reaches_host "api.eu.mistral.ai" "*.mistral.ai:8443" ]);
    (* Refused: a real credential besides (S3); api_check greps "real
       ANTHROPIC_API_KEY" in each. *)
    row "mock, an API key from control (api_check S3, 1)" ~held:[ (api_key, "CTLSECRET2") ]
      {|{"agent": "mock", "secrets": {"ANTHROPIC_API_KEY": {"from": "control"}}, "egress": {"require": "allowlist"}}|}
      (hosts [ holding api_key ]);
    row "claude kept, an API key from control (api_check S3, 2)" ~held:[ (api_key, "CTLSECRET2") ]
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}, "ANTHROPIC_API_KEY": {"from": "control"}}, "egress": {"require": "allowlist"}}|}
      (hosts [ holding api_key ]);
    row "claude kept, an API key as a value (api_check S3, 3)"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}, "ANTHROPIC_API_KEY": {"value": "APISECRET1"}}, "egress": {"require": "allowlist"}}|}
      (hosts [ holding api_key ]);
    row "claude kept, an API key in env (api_check S3, 4)"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}}, "env": {"ANTHROPIC_API_KEY": "ENVSECRET1"}, "egress": {"require": "allowlist"}}|}
      (hosts [ holding api_key ]);
    row "mock, an API key in env (api_check S3, 5)"
      {|{"agent": "mock", "env": {"ANTHROPIC_API_KEY": "ENVSECRET1"}, "egress": {"require": "allowlist"}}|}
      (hosts [ holding api_key ]);
    row "claude kept, an API key as a file"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}, "ANTHROPIC_API_KEY": {"value": "APISECRET1", "as": "file"}}}|}
      (hosts [ holding api_key ]);
    (* From control implies a credential variable (put_sandbox refuses
       another); counted here too. *)
    row "mock, a secret from control that is no credential" {|{"agent": "mock", "secrets": {"GIT_TOKEN": {"from": "control"}}}|}
      (hosts [ holding "GIT_TOKEN" ]);
    (* Refused: a model host on another port (S7); api_check greps
       ":8443 (reaches|names) the model API host api.anthropic.com". *)
    row "mock, the model host on 8443 (api_check S7, 1)"
      {|{"agent": "mock", "egress": {"allow": ["api.anthropic.com:8443"], "require": "allowlist"}}|}
      (hosts [ reaches "api.anthropic.com:8443" ]);
    row "claude kept, the model host on 8443 (api_check S7, 2)"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}}, "egress": {"allow": ["api.anthropic.com:8443"], "require": "allowlist"}}|}
      (hosts [ other_port "api.anthropic.com:8443" ]);
    (* The staging API, which it reaches there, rather than the model host
       the proxy refuses on 8443. *)
    row "claude kept, *.anthropic.com on 8443 (api_check S7, 3)"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}}, "egress": {"allow": ["*.anthropic.com:8443"], "require": "allowlist"}}|}
      (hosts [ reaches_host "api-staging.anthropic.com" "*.anthropic.com:8443" ]);
    row "claude kept, api.anthropic.com on 8443 and staging allowed"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}}, "egress": {"allow": ["api.anthropic.com:8443", "api-staging.anthropic.com"]}}|}
      (hosts [ reaches_host "api-staging.anthropic.com" "api-staging.anthropic.com"; other_port "api.anthropic.com:8443" ]);
    (* Both at once (api_check greps "reaches the model API host.*; the
       sandbox would hold the real ANTHROPIC_API_KEY"). *)
    row "mock, the model host and an API key from control (api_check: both)" ~held:[ (api_key, "CTLSECRET2") ]
      {|{"agent": "mock", "secrets": {"ANTHROPIC_API_KEY": {"from": "control"}}, "egress": {"allow": ["api.anthropic.com"], "require": "allowlist"}}|}
      (hosts [ reaches "api.anthropic.com"; holding api_key ]);
    (* What api_check cannot reach. *)
    row "claude, injection off" ~injection:false
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}}}|}
      (hosts [ injection_off; holding oauth ]);
    row "claude, the OAuth token from a control that has none"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"from": "control"}}}|}
      (hosts [ no_keepable (Some (oauth ^ " from a control that has none")); holding oauth ]);
    row "claude, the OAuth token as a file, from a control that has none, and an API key"
      {|{"agent": "claude", "secrets": {"ANTHROPIC_API_KEY": {"value": "APISECRET1"}, "CLAUDE_CODE_OAUTH_TOKEN": {"from": "control", "as": "file"}}}|}
      (hosts
         [
           no_keepable (Some (api_key ^ ", " ^ oauth ^ " as a file and from a control that has none"));
           holding (api_key ^ ", " ^ oauth);
         ]);
    row "claude, no credential" {|{"agent": "claude"}|} (hosts [ no_keepable None ]);
    row "vibe, no credential" {|{"agent": "vibe"}|} (hosts [ no_keepable_of [ mistral_key ] None ]);
    row "vibe, the API key in env"
      {|{"agent": "vibe", "env": {"MISTRAL_API_KEY": "ENVSECRET1"}}|}
      (hosts [ no_keepable_of [ mistral_key ] None; holding mistral_key ]);
    row "vibe kept, the model host on 8443"
      {|{"agent": "vibe", "secrets": {"MISTRAL_API_KEY": {"value": "MISTRALSECRET1"}}, "egress": {"allow": ["api.mistral.ai:8443"], "require": "allowlist"}}|}
      (hosts [ other_port_host "api.mistral.ai" "api.mistral.ai:8443" ]);
    row "claude, the OAuth token as a file"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1", "as": "file"}}}|}
      (hosts [ no_keepable (Some (oauth ^ " as a file")); holding oauth ]);
    row "claude, the OAuth token as a file and in env"
      {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1", "as": "file"}}, "env": {"CLAUDE_CODE_OAUTH_TOKEN": "ENVSECRET1"}}|}
      (hosts [ no_keepable (Some (oauth ^ " as a file")); holding oauth ]);
    (* Patterns Spec refuses, so they never reach of_spec. *)
    row "*.com" {|{"agent": "mock", "egress": {"allow": ["*.com"]}}|} (not_a_pattern "*.com");
    row "*" {|{"agent": "mock", "egress": {"allow": ["*"]}}|} (not_a_pattern "*");
    row "a port that is no number" {|{"agent": "mock", "egress": {"allow": ["api.anthropic.com:https"]}}|}
      (not_a_pattern "api.anthropic.com:https");
    row "an IPv6 literal, bracketed" {|{"agent": "mock", "egress": {"allow": ["[::1]:443"]}}|} (not_a_pattern "[::1]:443");
    row "an IPv6 literal" {|{"agent": "mock", "egress": {"allow": ["::1"]}}|} (not_a_pattern "::1");
    row "an empty credential" {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": ""}}}|}
      (Spec_error "secrets.CLAUDE_CODE_OAUTH_TOKEN.value must be a non-empty string");
  ]

let of_row r =
  match Spec.of_json (Yojson.Safe.from_string r.spec) with
  | Error e -> Error e
  | Ok spec ->
      let agent = Option.get (Agent.find spec.agent) in
      Ok (Egress.reasons ~injection:r.injection ~credential:(fun v -> List.assoc_opt v r.held) agent spec)

let contains s sub =
  let n = String.length sub in
  let rec at i = i + n <= String.length s && (String.sub s i n = sub || at (i + 1)) in
  at 0

let table () =
  List.iter
    (fun r ->
      match (r.expected, of_row r) with
      | Label (label, why), Ok reasons ->
          let t = Egress.of_reasons reasons in
          Alcotest.(check string) (r.name ^ ": label") label (Egress.label_text (Egress.label t));
          Alcotest.(check (option string)) (r.name ^ ": reasons") why (Egress.why t)
      | Spec_error e, Error e' -> Alcotest.(check string) (r.name ^ ": spec error") e e'
      | Label _, Error e -> Alcotest.failf "%s: the spec is refused: %s" r.name e
      | Spec_error _, Ok _ -> Alcotest.failf "%s: the spec is accepted" r.name)
    rows

(* Every string a reason holds, besides its sentence. *)
let strings_of (r : Egress.reason) =
  Egress.sentence r
  ::
  (match r with
  | Model_host_reached { pattern; host } | Model_host_other_port { pattern; host } -> [ pattern; host ]
  | Injection_off -> []
  | Not_injectable name -> [ name ]
  | No_keepable { keepable; given } -> keepable @ List.map fst given
  | Holds held -> List.map fst held
  | Unreadable_pattern text -> [ text ])

(* No reason quotes a secret's value, in its fields or its sentence. *)
let no_secret () =
  List.iter
    (fun r ->
      match of_row r with
      | Ok reasons ->
          let out = String.concat "\n" (List.concat_map strings_of reasons) in
          List.iter
            (fun v -> if contains out v then Alcotest.failf "%s: the reasons hold the value %s" r.name v)
            secrets
      | Error _ -> ())
    rows

(* The reasons themselves, for the rows that have one of each kind. *)
(* A reason, for a failure's message. *)
let show (r : Egress.reason) =
  let from = function Egress.Secret_value -> "value" | Secret_from_control -> "control" | Env -> "env" in
  let strings l = "[" ^ String.concat "; " l ^ "]" in
  match r with
  | Model_host_reached { pattern; host } -> Printf.sprintf "Model_host_reached %s %s" pattern host
  | Model_host_other_port { pattern; host } -> Printf.sprintf "Model_host_other_port %s %s" pattern host
  | Injection_off -> "Injection_off"
  | Not_injectable name -> "Not_injectable " ^ name
  | No_keepable { keepable; given } -> 
      let how = function Egress.As_file -> "file" | Control_has_none -> "none" in
      Printf.sprintf "No_keepable %s %s" (strings keepable)
        (strings (List.map (fun (v, why) -> String.concat "," (v :: List.map how why)) given))
  | Holds held -> "Holds " ^ strings (List.map (fun (v, f) -> v ^ "," ^ from f) held)
  | Unreadable_pattern text -> Printf.sprintf "Unreadable_pattern %S" text

let reason = Alcotest.testable (fun ppf r -> Format.pp_print_string ppf (show r)) ( = )

let typed () =
  let reasons name =
    match List.find_opt (fun r -> r.name = name) rows with
    | Some r -> Result.get_ok (of_row r)
    | None -> Alcotest.failf "no row %s" name
  in
  let check name expected = Alcotest.(check (list reason)) name expected (reasons name) in
  check "claude, an API key (api_check: \"with an API key\", greps ANTHROPIC_API_KEY)"
    [ No_keepable { keepable = [ oauth ]; given = [ (api_key, []) ] }; Holds [ (api_key, Secret_value) ] ];
  check "mock, the model host and an API key from control (api_check: both)"
    [
      Model_host_reached { pattern = "api.anthropic.com"; host = "api.anthropic.com" };
      Holds [ (api_key, Secret_from_control) ];
    ];
  check "claude kept, an API key in env (api_check S3, 4)" [ Holds [ (api_key, Env) ] ];
  check "claude kept, the model host on 8443 (api_check S7, 2)"
    [ Model_host_other_port { pattern = "api.anthropic.com:8443"; host = "api.anthropic.com" } ];
  check "mock, the model host on 8443 (api_check S7, 1)"
    [ Model_host_reached { pattern = "api.anthropic.com:8443"; host = "api.anthropic.com" } ];
  check "claude, injection off" [ Injection_off; Holds [ (oauth, Secret_value) ] ];
  check "claude, the OAuth token as a file and in env"
    [ No_keepable { keepable = [ oauth ]; given = [ (oauth, [ As_file ]) ] }; Holds [ (oauth, Secret_value); (oauth, Env) ] ];
  (* The safe label from no reason only, and each reason alone gives the
     other. *)
  Alcotest.(check string) "no reason" "allowlist" (label (Egress.of_reasons []));
  List.iter
    (fun r -> Alcotest.(check string) (Egress.sentence r) "hosts" (label (Egress.of_reasons [ r ])))
    [
      Egress.Model_host_reached { pattern = "p"; host = "h" };
      Model_host_other_port { pattern = "p"; host = "h" };
      Injection_off;
      Not_injectable "a";
      No_keepable { keepable = []; given = [] };
      Holds [ ("V", Env) ];
      Unreadable_pattern "p";
    ];
  check "mock, no credential" []

(* A label control writes on a container is read back as itself. *)
let labels () =
  List.iter
    (fun l ->
      let text = Egress.label_text l in
      Alcotest.(check string) text text (Egress.label_text (Egress.label_of_text text));
      Alcotest.(check bool) (text ^ ", the same") true (Egress.label_of_text text = l))
    [ Egress.Egress_open; Egress_hosts; Egress_allowlist ];
  Alcotest.(check bool) "an unknown one" true (Egress.label_of_text "Hosts" = Egress_open)

let pattern p = Result.get_ok (Egress_policy.pattern_of_string p)

(* What no row of the table reaches: agents that Agent.all does not hold,
   built here. *)
let synthetic () =
  let spec json = Result.get_ok (Spec.of_json (Yojson.Safe.from_string json)) in
  let mock = spec {|{"agent": "mock"}|} in
  let reasons ?(agent = Agent.mock) spec = Egress.reasons ~injection:true ~credential:(fun _ -> None) agent spec in
  let check name expected got = Alcotest.(check (list reason)) name expected got in
  (* A pattern the proxy would not read: never "reaches nothing". *)
  let unreadable = { Agent.mock with model_hosts = [ "Not A Host!" ] } in
  check "an agent's unreadable model host" [ Unreadable_pattern "Not A Host!" ] (reasons ~agent:unreadable mock);
  check "beside an egress.allow pattern reaching a model host"
    [
      Unreadable_pattern "Not A Host!";
      Model_host_reached { pattern = "api.anthropic.com"; host = "api.anthropic.com" };
    ]
    (reasons ~agent:unreadable (spec {|{"agent": "mock", "egress": {"allow": ["api.anthropic.com"]}}|}));
  Alcotest.(check string) "its label" "hosts" (label (Egress.of_reasons (reasons ~agent:unreadable mock)));
  (* An agent with a model host whose credential control cannot keep (no
     CA variable): no agent of today. *)
  check "an agent control cannot keep a credential for" [ Not_injectable "mock" ]
    (reasons ~agent:{ Agent.mock with model_hosts = [ "api.anthropic.com" ] } mock)

(* Covers is the proxy's matcher; pinned on the cases that matter. *)
let covers () =
  List.iter
    (fun (p, h, expected) -> Alcotest.(check bool) (p ^ " " ^ h) expected (Egress.covers (pattern p) h))
    [
      ("api.anthropic.com", "api.anthropic.com", true);
      ("api.anthropic.com:8443", "api.anthropic.com", true);
      ("*.anthropic.com", "api.anthropic.com", true);
      ("*.anthropic.com:8443", "api.anthropic.com", true);
      ("*.anthropic.com", "anthropic.com", false);
      ("anthropic.com", "api.anthropic.com", false);
      ("*.api.anthropic.com", "api.anthropic.com", false);
      ("xapi.anthropic.com", "api.anthropic.com", false);
    ];
  Alcotest.(check (list int)) "ports" [ 443; 8443; 443 ]
    (List.map (fun p -> Egress_policy.pattern_port (pattern p)) [ "a.b"; "a.b:8443"; "*.a.b" ]);
  List.iter
    (fun p -> Alcotest.(check bool) ("unreadable: " ^ p) true (Result.is_error (Egress_policy.pattern_of_string p)))
    [ "not a pattern"; "a.b:x"; "a.b:0"; "*"; "::1" ]

let keep_credential () =
  let kept ?(injection = true) ?(held = []) spec =
    let spec = Result.get_ok (Spec.of_json (Yojson.Safe.from_string spec)) in
    let agent = Option.get (Agent.find spec.agent) in
    Option.map
      (fun (c : Agent.credential) -> c.var)
      (Egress.keep_credential ~injection ~credential:(fun v -> List.assoc_opt v held) agent spec)
  in
  let check name expected got = Alcotest.(check (option string)) name expected got in
  let v = {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}}}|} in
  check "a value" (Some oauth) (kept v);
  check "injection off" None (kept ~injection:false v);
  check "mock" None (kept {|{"agent": "mock", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1"}}}|});
  check "as a file" None
    (kept {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "OAUTHSECRET1", "as": "file"}}}|});
  check "an API key (no placeholder)" None
    (kept {|{"agent": "claude", "secrets": {"ANTHROPIC_API_KEY": {"value": "APISECRET1"}}}|});
  let c = {|{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"from": "control"}}}|} in
  check "from control" (Some oauth) (kept ~held:[ (oauth, "CTLSECRET1") ] c);
  check "from a control without it" None (kept c);
  check "from a control with it empty" None (kept ~held:[ (oauth, "") ] c)

let () =
  Alcotest.run "egress"
    [
      ( "of_spec",
        [
          Alcotest.test_case "the table" `Quick table;
          Alcotest.test_case "no secret in a reason" `Quick no_secret;
          Alcotest.test_case "the reasons, typed" `Quick typed;
          Alcotest.test_case "what no row reaches" `Quick synthetic;
          Alcotest.test_case "labels" `Quick labels;
          Alcotest.test_case "covers" `Quick covers;
          Alcotest.test_case "keep_credential" `Quick keep_credential;
        ] );
    ]
