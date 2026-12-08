(** One lock per name, for control's operations on a sandbox (see
    [Context.with_lock]). For a single domain. *)

type t

val create : unit -> t

val with_lock : t -> string -> (unit -> 'a) -> 'a
(** [with_lock t name f] runs [f] holding [name]'s lock. The wait for it can
    be cancelled; [f] cannot, so that an operation is not cut midway, and
    the lock is held for as long as [f] runs. If [f] raises, the lock is
    released and the next operation on the name runs. Not reentrant: [f]
    must not take the same name's. *)

val try_with_lock : t -> string -> (unit -> 'a) -> 'a option
(** The same without a wait: [None], and [f] not run, if [name]'s lock is held
    or awaited. *)

val held : t -> string list
(** For tests: the names whose lock is held or awaited, sorted. *)
