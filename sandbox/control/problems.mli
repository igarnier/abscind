(** The problems of each sandbox, for its record and the event stream (see
    the README). The table is this module's alone. Its rules: a key is in a
    sandbox's list once, and a repeat only counts; an event ("problems") is
    sent when a key appears or disappears, never for a repeat; an agent
    probing hosts cannot make a list grow without end. *)

type problem = private {
  kind : string;
  problem_key : string;  (** Unique in a sandbox's list, stable while the problem lasts. *)
  since : float;
  mutable last : float;
  mutable count : int;
  problem_detail : (string * Yojson.Safe.t) list;
  message : string;  (** For a person; never a credential. *)
}

val problems_json : Spec.Name.t -> Yojson.Safe.t
(** The list for the sandbox of that name, oldest first. *)

val raise_problem :
  Spec.Name.t -> kind:string -> key:string -> ?detail:(string * Yojson.Safe.t) list -> string -> unit
(** [raise_problem name ~kind ~key message]: a new problem, or one more
    occurrence of the one with that key. *)

val clear_problems : Spec.Name.t -> (problem -> bool) -> unit
(** Drops those selected of the sandbox's. *)

val clear_problems_everywhere : (problem -> bool) -> unit
(** The same for every sandbox. *)

val forget_problems : Spec.Name.t -> unit
(** All of a deleted sandbox's, without an event: Podman's remove event says
    it is gone. *)
