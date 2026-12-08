(** Running [podman], never without a limit: a command that does not end would
    hold its sandbox's lock, and the request, for ever (6b3yvykd). *)

exception Hung of string
(** A command of {!podman}'s did not end in time, in words for the client; it
    is logged where it is raised. What the command did is not known, so this is
    not an [Error], which callers read as "there is none". An operation that
    has something to undo catches it, undoes what it can (whose commands can
    hang as well) and raises it again; the API answers 504 [podman_timeout]
    ([Api.handle]). An answer that has begun cannot become a 504: an [`Expert]
    that calls {!podman} catches it itself. *)

val podman : _ Context.ctx -> ?stdin:string -> ?waits:float -> string list -> (string, string) result
(** [podman ctx args]: its stdout, or its stderr as the error. Arguments are
    visible to every process of the user: a secret goes through [stdin].
    Raises {!Hung} past [ctx.podman_deadline] seconds and [waits], those the
    command waits by itself ([--time]): see {!Limited.run} for how it is
    ended, with a grace of 5 s. *)

val exists : _ Context.ctx -> [ `Image | `Network | `Volume ] -> string -> (bool, string) result
(** Whether there is one of that name; an [Error] if Podman cannot say, which is
    not a no (zrsqh4hn). Raises {!Hung}. *)

val podman_by :
  _ Context.ctx ->
  deadline:float ->
  ?stdin:string ->
  string list ->
  (string, [> `Failed of string | `Timeout ]) result
(** The same, with the caller's own deadline in place of control's: an [exec],
    killed at once (SIGKILL) at [deadline] on control's clock ([`Timeout]); not
    started if it has passed. Never raises {!Hung}. *)

val name_in_use : string -> bool
(** Whether an error of {!podman}'s [run] is that a container of that name
    exists. For that command's own error only. *)

val already_connected : string -> bool
(** Whether an error of [network connect] is that the container is on that
    network already. *)

val by :
  _ Context.ctx -> deadline:float -> (unit -> ('a, ([> `Timeout ] as 'e)) result) -> ('a, 'e) result
(** [by ctx ~deadline f]: [f ()], cancelled at [deadline] on control's clock
    ([`Timeout]); not started if it has passed. For what {!podman_by} cannot
    do: a command whose input or output is streamed. *)

val seconds_left : _ Context.ctx -> deadline:float -> string
(** For [timeout] in the container: the whole seconds left until [deadline],
    rounded up, at least 1, so that {!by}'s comes first. *)
