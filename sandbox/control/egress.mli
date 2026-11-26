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
(** Every agent's model API hosts. *)

val split_pattern : string -> string * string
(** A normalized egress pattern's host part and port (["443"] when none). *)

val covers : string -> string -> bool
(** Whether a pattern reaches a host, on whatever port. *)

val of_spec :
  injection:bool -> credential:(string -> string option) -> Agent.t -> Spec.t -> string * string option
(** ["allowlist"], [None]; or ["hosts"] and every reason, joined by ["; "]. *)
