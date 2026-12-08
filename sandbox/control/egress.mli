(** A sandbox's egress label (B2b), as its record says and egress.require
    checks: ["allowlist"] when it reaches every model API host only through
    the egress proxy with control's credential, and holds no real
    credential besides; else ["hosts"]. [credential] is control's lookup of
    the credentials it holds ([{"from": "control"}]); [injection] its
    switch (off with --no-egress-injection). *)

val secret_value : credential:(string -> string option) -> Spec.secret -> string -> string
(** A secret's value: its own, or control's ([""] when control has none). *)

val keep_credential :
  injection:bool -> credential:(string -> string option) -> Agent.t -> Spec.t -> Agent.credential option
(** The credential control keeps for a sandbox (egress stage b): the first of
    the agent's credentials that has a placeholder and that the spec gives as
    an environment variable, not empty, when injection is on and the agent
    can be made to trust abscind's CA. *)

val model_hosts : string list
(** Every agent's model API hosts, its provider's others included
    ([Agent.other_model_hosts]). *)

val covers : Egress_policy.pattern -> string -> bool
(** Whether a pattern reaches a host, on its port. This is the egress
    proxy's own matcher ({!Egress_policy.matches}), not a copy: keep it so,
    or what control counts and what the proxy lets through can part. *)

type held_from = Secret_value | Secret_from_control | Env
(** Where a real credential in the sandbox comes from: a secret given by
    value, a secret from control, the spec's env. *)

type not_kept = As_file | Control_has_none
(** Why control cannot keep a credential of a kind it could: given as a file;
    from control, which holds none. *)

type reason =
  | Model_host_reached of { pattern : string; host : string }
      (** egress.allow's [pattern] reaches the model API host [host] without
          control's credential. One reason per pattern, with the first such
          host. *)
  | Model_host_other_port of { pattern : string; host : string }
      (** It names a host whose 443 control's credential goes to, on another
          port, which the proxy refuses (S7b): counted all the same. *)
  | Injection_off  (** The agent's own model hosts, with --no-egress-injection. *)
  | Not_injectable of string  (** The agent's own model hosts, an agent control cannot keep a credential for. *)
  | No_keepable of { keepable : string list; given : (string * not_kept list) list }
      (** The agent's own model hosts, and no credential control can keep:
          those it could ([keepable]), and the credential variables given,
          each with why it is not kept ([[]]: not one of [keepable]). *)
  | Holds of (string * held_from) list
      (** Real credentials the sandbox would hold, never empty (S3). *)
  | Unreadable_pattern of string
      (** A model host of the agent's that the proxy would not read as a
          pattern: what it reaches is unknown, so it is never taken to reach
          nothing. No agent of today; the spec's patterns are read already. *)
(** Why a sandbox's egress is not "allowlist". Names and patterns, never a
    value. *)

type t = private Allowlist | Hosts of reason * reason list
(** At least one reason for [Hosts]; built by {!of_reasons} only. *)

val reasons :
  injection:bool -> credential:(string -> string option) -> Agent.t -> Spec.t -> reason list
(** Every reason, in the order {!why} gives them. *)

val of_reasons : reason list -> t
(** [Allowlist] for no reason, the only way to it. *)

val of_spec : injection:bool -> credential:(string -> string option) -> Agent.t -> Spec.t -> t
(** [of_reasons (reasons ...)]. *)

(** What a sandbox's record says of its egress. *)
type label =
  | Egress_open
      (** Made before the egress proxy, or with a label that this control does
          not know. Control raises no "proxy-down" or "proxy-dns" on it. *)
  | Egress_hosts
  | Egress_allowlist

val label : t -> label
(** Never [Egress_open]: control makes none. *)

val label_text : label -> string
(** ["open"], ["hosts"] or ["allowlist"]: in records, in /v1/info, and as the
    container's label. *)

val label_of_text : string -> label
(** [Egress_open] for a text it does not know. *)

val sentence : reason -> string
(** A reason for a person: what to change. *)

val explain : reason -> reason list -> string
(** The sentences of [Hosts]' reasons, joined by ["; "]. *)

val why : t -> string option
(** The reasons' sentences, joined by ["; "]; [None] for [Allowlist]. *)
