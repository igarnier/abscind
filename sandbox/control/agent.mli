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

val claude : t
val mock : t
(** For tests: answers from a script, no model, no credential. *)

val all : t list
val default : t
(** When a spec names none. *)

val names : string list
val find : string -> t option

val image : set:(string * string) list -> t -> string
(** Its default image: the one [set] gives for its name (control's options), or
    its own, or else what this gives for the default agent. *)

val image_label : string
(** The label that names the agents an image has. *)

val of_label : string -> string list
(** The names in it. *)

val in_image : protocol:string -> label:(string option, 'e) result -> t -> (bool, 'e) result
(** Whether an image with that {!image_label}, if it has one ([Ok None]: it has
    none), can run the agent. Without one, it is from before the label: accepted
    if control's interface number, [protocol], is 2, and refused by any other.
    An [Error], a label that could not be read, stays one: it is not "none". *)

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
