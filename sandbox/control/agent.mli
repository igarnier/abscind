(** The agents control can run, each with what is peculiar to it: control
    and the spec read these, and never test an agent's name themselves.
    Adding an agent is adding a value to {!all} (and its adapter to the
    image). *)

(** A credential an agent accepts, from the spec's secrets or from control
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

type t = {
  name : string;  (** As in the spec's [agent]. *)
  adapter : string;  (** The ACP adapter, in the image. *)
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
  models_api : (string * (string * string) list) option;
      (** Where its API lists models (a URL answering like Anthropic's
          GET /v1/models: [data], [has_more], [last_id]) and the headers it
          needs besides the credential. *)
  state_dir : string;
      (** Where the agent keeps its sessions: the agent-state volume. Its
          name does not depend on the agent, so a sandbox recreated for the
          same key with kept volumes but another agent mounts the same
          volume, possibly at another path: harmless, the other agent just
          finds files it ignores. *)
}

val claude : t
val mock : t
(** For tests: answers from a script, no model, no credential. *)

val all : t list
val default : t
(** When a spec names none. *)

val names : string list
val find : string -> t option

val injectable : t -> bool
(** Whether control can keep a credential of the agent's and let the egress
    proxy set it (stage b): one of them has a placeholder, and the agent can
    be made to trust abscind's CA. *)

val ca_hosts : string list
(** The hosts abscind's CA may sign for: the model hosts of the
    {!injectable} agents. *)

val credential_vars : string list
(** The credentials control may hold (see Credentials) and provide
    ([{"from": "control"}]): every agent's credentials. *)
