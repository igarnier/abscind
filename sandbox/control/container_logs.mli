(** How every container control runs logs: to a file of its own, of a bounded
    size, whatever the host's default (S6). *)

val log_driver : string
val log_max_size : string

val log_args : string list
(** For [podman run] and [create]. *)

val old_log_drivers : _ Context.ctx -> unit
(** Warns of the sandboxes made before that, with a problem on each. Once, at
    the start. *)
