(** The model credentials control holds, and what it does with a spec's.

    The table is this module's alone: in memory, filled once at the start,
    never written, logged or given to a command. *)

val load_credentials : unit -> unit
(** From [$CREDENTIALS_DIRECTORY], if set. Once, before anything is served. *)

val credential : string -> string option
(** The credential control holds for that variable: loaded, else from its
    own environment. *)

val agent_of : Spec.t -> Agent.t
(** Always known, since the spec was checked. *)

(** {!Egress}'s functions, with control's switch and credentials: *)

val secret_value : Spec.secret -> string -> string
val keep_credential : _ Context.ctx -> Agent.t -> Spec.t -> Agent.credential option
val egress_of : _ Context.ctx -> Agent.t -> Spec.t -> Egress.t
