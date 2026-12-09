(* The agents control can run, each with what is peculiar to it: control
   and the spec read these, and never test an agent's name themselves.
   Adding an agent is adding a value to [all] (and its adapter to the
   image). *)

(* A credential an agent accepts, from the spec's secrets or from control
   (see Credentials). *)
type credential = {
  var : string;  (** The environment variable the agent reads it from. *)
  inject : [ `Bearer | `Header of string ];
      (** How the egress proxy would set it on the model API's requests
          (egress stage b): [Authorization: Bearer], or that header. *)
  placeholder : (unit -> string) option;
      (** A fresh fake shaped like the real credential, for the sandbox while
          the proxy holds the real one: only once shown to work with this
          agent. [None]: the real credential goes into the sandbox. *)
}

type models_api = {
  url : string;
  headers : (string * string) list;  (** Besides the credential. *)
  format : [ `Pages | `Vibe_catalog ];
      (** [`Pages]: like Anthropic's GET /v1/models ([data], [has_more],
          [last_id]); [`Vibe_catalog]: Mistral's model catalog for Vibe
          ({!Models.catalog_of_json}), one answer. *)
  unlisted : [ `Resolved | `Runs_default ];
      (** What the agent does with a model not in that list. [`Resolved]: it
          resolves the name itself (an alias, a full id), so control takes
          it. [`Runs_default]: it runs its default model instead without
          saying so, so control refuses it when it has the list
          ({!Models.listed}). *)
}
(** Where an agent's API lists its models, and how it answers. *)

type t = {
  name : string;  (** As in the spec's [agent]. *)
  adapter : string;  (** The ACP adapter, in the image. *)
  image : string option;
      (** Its default image, which the pipeline builds: one per agent, so that a
          sandbox has nothing of another's (jkh0k977). [None]: the default
          agent's, as every image has the mock. *)
  model_hosts : string list;
      (** Hosts every sandbox of this agent reaches, besides its spec's. *)
  other_model_hosts : string list;
      (** Its provider's other inference hosts, which the agent does not use:
          not reached unless a spec allows them, and then through a plain
          tunnel that takes any credential, so they count against
          "allowlist" (Egress). No CA, no termination. *)
  credentials : credential list;
  env : (string * string) list;  (** Set unless the spec sets them. *)
  ca_env : string option;
      (** The variable naming an extra CA certificate file the agent trusts
          besides the system's, for the egress proxy's (stage b);
          [None]: no way to, so no injection for it. *)
  aliases : (string * string) list;
      (** Model names the agent itself resolves (id, display name), offered
          first; the whole list when its API cannot be asked. *)
  default_model : string option;
  model_var : string option;
      (** The variable its adapter reads its starting model from (the spec's
          [model]); [None]: the agent has no model to choose. *)
  models_api : models_api option;  (** [None]: no list to ask for. *)
  state_dir : string;
      (** Where the agent keeps its sessions: the agent-state volume. Its
          name does not depend on the agent, so a sandbox recreated for the
          same key with kept volumes but another agent mounts the same
          volume, possibly at another path: harmless, the other agent just
          finds files it ignores. *)
}

let random_chars n =
  let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_" in
  In_channel.with_open_bin "/dev/urandom" (fun ic ->
      String.init n (fun _ -> alphabet.[Char.code (input_char ic) land 63]))

let claude =
  {
    name = "claude";
    adapter = "/opt/agent/bin/claude_adapter";
    image = Some "localhost/abscind-agent-claude:latest";
    model_hosts = [ "api.anthropic.com" ];
    (* Checked 2026-12-09 (4tm76d9c): Anthropic's docs name api.anthropic.com
       alone (platform.claude.com/docs/en/api/overview; residency is a
       request's inference_geo, not a host). Claude Code 2.1.325 names
       api-staging.anthropic.com beside it, as one of its API hosts. Without a
       key, both answer GET /v1/models and POST /v1/messages alike (401, "x-api-key
       header is required"); its mcp-proxy hosts answer 404 there, and
       console. and claude.anthropic.com redirect. *)
    other_model_hosts = [ "api-staging.anthropic.com" ];
    credentials =
      [
        (* sk-ant-oat01-…: Claude Code started and sent such a fake (a 401
           from the API), bf70wjnz. *)
        {
          var = "CLAUDE_CODE_OAUTH_TOKEN";
          inject = `Bearer;
          placeholder = Some (fun () -> "sk-ant-oat01-" ^ random_chars 86 ^ "AA");
        };
        (* Not checked yet. *)
        { var = "ANTHROPIC_API_KEY"; inject = `Header "x-api-key"; placeholder = None };
      ];
    (* Claude Code's traffic besides the model API: telemetry, error
       reports, update checks. *)
    env = [ ("CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC", "1") ];
    (* Claude Code is Node. *)
    ca_env = Some "NODE_EXTRA_CA_CERTS";
    (* Claude Code's aliases: each family's current model for the account. *)
    aliases = [ ("default", "Default"); ("opus", "Opus"); ("sonnet", "Sonnet"); ("haiku", "Haiku") ];
    default_model = Some "default";
    model_var = Some "CLAUDE_MODEL";
    (* Takes a Claude Code OAuth token too (tried, ja0m2z73). *)
    models_api =
      Some
        {
          url = "https://api.anthropic.com/v1/models";
          headers = [ ("anthropic-version", "2023-06-01") ];
          format = `Pages;
          unlisted = `Resolved;
        };
    state_dir = "/home/agent/.claude";
  }

(* Mistral Vibe, through its own ACP server (vibe-acp): no adapter of ours
   is needed, agentd spawns the binary directly. The credential is an API
   key; with a placeholder of its shape (32 random alphanumerics) Vibe
   starts, answers over ACP (api_check) and does a turn (vibe_smoke.sh,
   2026-12-08), so the real key can stay with control (stage b). *)
let vibe =
  {
    name = "vibe";
    adapter = "/opt/agent/bin/vibe-acp";
    image = Some "localhost/abscind-agent-vibe:latest";
    model_hosts = [ "api.mistral.ai" ];
    (* Checked 2026-12-07: the regional ones are in Mistral's docs
       (docs.mistral.ai/inference/regional-inference); codestral's, with keys
       of its own, is in its announcement (mistral.ai/news/codestral) and no
       longer in the docs. Without a key (none was tried), all three answer
       /v1/models, /v1/chat/completions and /v1/fim/completions as
       api.mistral.ai does (401, "Missing or unsupported credentials"). *)
    other_model_hosts = [ "api.eu.mistral.ai"; "api.us.mistral.ai"; "codestral.mistral.ai" ];
    credentials =
      [
        {
          var = "MISTRAL_API_KEY";
          inject = `Bearer;
          placeholder = Some (fun () -> random_chars 32);
        };
      ];
    (* Vibe's home is the agent-state volume, so its sessions survive a
       suspend; no telemetry, update check, PR monitoring or connector
       discovery: none of it is needed, and each would be egress traffic. *)
    env =
      [
        ("VIBE_HOME", "/home/agent/.vibe");
        ("VIBE_ENABLE_TELEMETRY", "0");
        ("VIBE_ENABLE_UPDATE_CHECKS", "0");
        ("VIBE_ENABLE_PR_MONITORING", "0");
        ("VIBE_ENABLE_CONNECTORS", "0");
        (* At each session start Vibe fetches its org's managed config from
           its base URL, https://chat.mistral.ai by default, with the
           credential (vibe/core/config/admin_config.py): a host not in the
           sandbox's egress, so a refusal and a problem in every Vibe sandbox
           (tpp7p5ax). Loopback, over plain HTTP so not through HTTPS_PROXY:
           nothing listens, the fetch fails at once, and Vibe goes on without
           it, as it does when the endpoint is unreachable. An org's managed
           config does not apply in a sandbox. Port 9 because it is
           privileged: the agent, without CAP_NET_BIND_SERVICE, cannot listen
           there and answer the fetch with a config of its own, which would
           override this environment (api_check binds it as the agent). *)
        ("VIBE_VIBE_BASE_URL", "http://127.0.0.1:9");
        (* As for Claude (decision 5): edits are not asked for, the rest is. *)
        ("VIBE_DEFAULT_APPROVAL_POLICY", "accept-edits");
      ];
    (* Vibe's HTTP client honours SSL_CERT_FILE (vibe/utils/http.py). *)
    ca_env = Some "SSL_CERT_FILE";
    (* Vibe runs only a model of its config (f2n0myx4): its two built-in
       ones (vibe/core/config/vibe_schema.py, DEFAULT_MODELS, by their keys),
       which it has even when its catalog fetch fails, and its catalog's.
       Given another, it runs its default without a word. *)
    aliases = [ ("default", "Default"); ("mistral-large-4-0", "Mistral Large 4"); ("mistral-medium-3.5", "Mistral Medium 3.5") ];
    default_model = Some "default";
    model_var = Some "VIBE_ACTIVE_MODEL";
    (* The catalog Vibe 3.1.5 fetches at each start (vibe/core/model_catalog,
       seen in the egress proxy's log, 2026-12-09), not /v1/models, whose
       ids Vibe does not run. *)
    models_api =
      Some
        {
          url = "https://api.mistral.ai/v1/model-catalog?surface=vibe-code";
          headers = [];
          format = `Vibe_catalog;
          (* vibe_schema.py (_apply_active_model_fallback), and seen in three
             runs (f2n0myx4). *)
          unlisted = `Runs_default;
        };
    state_dir = "/home/agent/.vibe";
  }

(* For tests: answers from a script, no model, no credential. *)
let mock =
  {
    name = "mock";
    adapter = "/opt/agent/bin/mock_adapter";
    image = None;
    model_hosts = [];
    other_model_hosts = [];
    credentials = [];
    env = [];
    ca_env = None;
    aliases = [];
    default_model = None;
    model_var = None;
    models_api = None;
    state_dir = "/home/agent/.claude";
  }

let all = [ claude; vibe; mock ]
let default = claude
let names = List.map (fun a -> a.name) all
let find name = List.find_opt (fun a -> a.name = name) all

(* An agent's default image, given control's options ([set]: an agent's name
   and its image): its own, or else the default agent's. *)
let rec image ~set a =
  match (List.assoc_opt a.name set, a.image) with
  | Some i, _ | None, Some i -> i
  | None, None -> if a.name = default.name then invalid_arg "the default agent has no image" else image ~set default

(* The agents an image says it has, in its label: "claude,mock". *)
let image_label = "abscind.agents"
let of_label l = List.filter (( <> ) "") (List.map String.trim (String.split_on_char ',' l))

(* Whether an image with that label, if any, can run [a]. One without it is
   from before the label (jkh0k977): taken with interface 2, which such images
   speak, and refused from the next on, when none is left. A label that could
   not be read is neither: its error. *)
let in_image ~protocol ~label a =
  Result.map (function Some l -> List.mem a.name (of_label l) | None -> protocol = "2") label

(* Whether control can keep an agent's credential and let the egress proxy
   set it (stage b): a verified placeholder for one of its credentials, and
   a way to make it trust abscind's CA. *)
let injectable a = a.ca_env <> None && List.exists (fun c -> c.placeholder <> None) a.credentials

(* The hosts abscind's CA may sign for: the model hosts of the agents it
   can inject for. *)
let ca_hosts = List.sort_uniq compare (List.concat_map (fun a -> if injectable a then a.model_hosts else []) all)

(* The credentials control may hold (see Credentials) and provide
   ([{"from": "control"}]): every agent's credentials. *)
let credential_vars =
  List.fold_left
    (fun acc v -> if List.mem v acc then acc else acc @ [ v ])
    []
    (List.concat_map (fun a -> List.map (fun c -> c.var) a.credentials) all)
