(** Running [podman], and waiting no longer than a deadline. *)

val podman : _ Context.ctx -> ?stdin:string -> string list -> (string, string) result
(** [podman ctx args]: its stdout, or its stderr as the error. Arguments are
    visible to every process of the user: a secret goes through [stdin]. *)

val name_in_use : string -> bool
(** Whether an error of {!podman}'s [run] is that a container of that name
    exists. For that command's own error only. *)

val already_connected : string -> bool
(** Whether an error of [network connect] is that the container is on that
    network already. *)

val by :
  _ Context.ctx -> deadline:float -> (unit -> ('a, ([> `Timeout ] as 'e)) result) -> ('a, 'e) result
(** [by ctx ~deadline f]: [f ()], cancelled at [deadline] on control's clock
    ([`Timeout]); not started if it has passed. *)

val seconds_left : _ Context.ctx -> deadline:float -> string
(** For [timeout] in the container: the whole seconds left until [deadline],
    rounded up, at least 1, so that {!by}'s comes first. *)
