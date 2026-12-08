(** Files control writes in its state directory. These are plain system
    calls: they hold up every fiber while they run. *)

val write : perm:Unix.file_perm -> string -> string -> (unit, string) result
(** [write ~perm path contents]: a file written whole or not at all, of mode
    [perm]. A reader sees the old file or the new one, never a part, also
    after a crash. A failure (a full disk) leaves the old one, if any, and
    no temporary file; a crash may leave one, beside [path]. *)

val write_private : string -> string -> (unit, string) result
(** {!write}, for us alone: 0600. *)

val remove : string -> (unit, string) result
(** Removes a file; none there is no error. *)

val remove_temporaries : string -> unit
(** Removes the temporary files that a crash of {!write} left in a directory.
    Only for a directory no one else writes to at the time. What cannot be
    removed stays, without an error. *)

val write_all : Unix.file_descr -> string -> int -> unit
(** [write_all fd s off]: [s] from [off] to its end. Raises
    [Unix.Unix_error]. *)

val message : exn -> string
(** What a [Sys_error] or a [Unix.Unix_error] says; for another exception,
    [Printexc.to_string]. *)
