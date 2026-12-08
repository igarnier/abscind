(** A command that control waits for, but not for ever. Apart from [Podman] so
    that tests can reach it. *)

exception Late
(** It did not end within its limit. It was sent SIGTERM, and SIGKILL if it was
    still there after the grace: either way its process has ended. What it had
    done by then is not known. *)

type failure = {
  exited : int option;  (** Its exit status; [None] if a signal ended it, or it did not start. *)
  message : string;  (** Its stderr; what went wrong in words of Eio's, if it wrote none. *)
}

val run :
  _ Eio.Process.mgr ->
  clock:_ Eio.Time.clock ->
  limit:float ->
  grace:float ->
  ?stdin:string ->
  string list ->
  (string, failure) result
(** [run mgr ~clock ~limit ~grace argv]: its stdout, or how it failed. Raises
    {!Late} once [limit] seconds have passed, after at most [grace] more, also
    if it then ends well: there is one way to go on after a command that was
    late. The time is for all of it, a process that keeps its output open after
    it has ended included.

    SIGTERM first, since a [podman run] killed at once can leave processes that
    Podman does not know of (6b3yvykd). A process that SIGKILL does not end
    (it waits in the kernel, state D) is waited for, with no limit. *)
