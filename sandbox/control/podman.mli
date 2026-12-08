(** Running [podman], and waiting no longer than a deadline. *)

val podman : _ Context.ctx -> ?stdin:string -> string list -> (string, string) result
(** [podman ctx args]: its stdout, or its stderr as the error. Arguments are
    visible to every process of the user: a secret goes through [stdin]. *)

val by :
  _ Context.ctx -> deadline:float -> (unit -> ('a, ([> `Timeout ] as 'e)) result) -> ('a, 'e) result
(** [by ctx ~deadline f]: [f ()], cancelled at [deadline] on control's clock
    ([`Timeout]); not started if it has passed. *)
