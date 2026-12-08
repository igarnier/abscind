(** Creating and deleting sandboxes.

    A creation that fails leaves the sandbox's volumes, those it made and
    those it found, and nothing else, with two exceptions: a container of that
    name made meanwhile by someone else (another control on this Podman),
    where nothing is cleaned up, as it is not ours; and a cleanup that fails
    itself ({!delete_sandbox}), which is logged. *)

type put_result =
  | Created of Sandbox.sandbox
  | Existing of Sandbox.sandbox
  | Conflict of string * Sandbox.sandbox option
  | Invalid of string
  | Egress_refused of string  (** egress.require: why it would not be "allowlist". *)
  | Image_refused of string  (** The image speaks another interface (agent/PROTOCOL). *)
  | Failed of string

val put_sandbox : _ Context.ctx -> key:string -> Spec.t -> put_result
(** Creates the sandbox of [key] unless it exists. Takes the sandbox's lock
    ({!Context.with_lock}). *)

val delete_sandbox :
  ?keep_volumes:bool ->
  ?container:bool ->
  ?quiet:bool ->
  _ Context.ctx ->
  Spec.Name.t ->
  (unit, [> `Volumes_untouched of string | `Volumes_left of string ]) result
(** Removes everything the sandbox owns; what is already gone is no failure.
    After an error it can be called again.
    - [`Volumes_untouched]: its container could not be removed, and everything
      else is still there; or its directory could not be, or only in part, and
      its network, secrets and volumes are still there.
    - [`Volumes_left]: one volume or both are still there, or Podman cannot
      say; the rest is gone. Not with [keep_volumes].

    A network or a secret that Podman does not remove is passed over, and is
    found by its name at a later call. Without [container], only its leftovers
    (secrets, token), never a running container. Does not take the sandbox's
    lock: to be called with it held. *)

val wait_ready : _ Context.ctx -> ?since:float -> Spec.Name.t -> (unit, [> `Not_ready | `Stopped ]) result
(** Waits for agentd's readiness line in the container's log, printed after
    [since] (epoch seconds, cut to whole ones) if given. [`Not_ready] after
    75 waits of 0.2 s: 15 s, and the time the podman commands take, which has
    no bound. [`Stopped]: the container does not run, or Podman cannot say. *)

val not_ready : string
(** What [`Not_ready] means, in words. *)
