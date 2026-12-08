(** Creating and deleting sandboxes.

    A creation that fails leaves the sandbox's volumes, those it made and those
    it found, and nothing else. Two exceptions:
    - a container of that name that another made meanwhile (another control on
      this Podman) stays, and what is named after it, whatever the error was: a
      creation removes only the container that has its own random value
      ({!Sandbox.creation_label});
    - a cleanup that fails, or hangs, is logged, and leaves what it did not
      reach. If the container may be there, its {!Sandbox.starting} file says
      that it is half made, and the next {!put_sandbox} of the key removes it
      and starts afresh. The same after control was killed in a creation. *)

type put_result =
  | Created of Sandbox.sandbox
  | Existing of Sandbox.sandbox
  | Conflict of string * Sandbox.sandbox option
  | Invalid of string
  | Egress_refused of string  (** egress.require: why it would not be "allowlist". *)
  | Image_refused of string  (** The image speaks another interface (agent/PROTOCOL). *)
  | Image_lacks_agent of string  (** The image does not have the spec's agent: why. *)
  | Failed of string

val put_sandbox : _ Context.ctx -> key:string -> Spec.t -> put_result
(** Creates the sandbox of [key] unless it exists. Takes the sandbox's lock
    ({!Context.with_lock}). Raises {!Podman.Hung}, its cleanup tried. *)

val delete_sandbox :
  ?keep_volumes:bool ->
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
    found by its name at a later call. Raises {!Podman.Hung}: what it had not
    reached by then is still there, and it can be called again too. Does not
    take the sandbox's lock: to be called with it held. *)

val wait_ready : _ Context.ctx -> ?since:float -> Spec.Name.t -> (unit, [> `Not_ready | `Stopped ]) result
(** Waits for agentd's readiness line in the container's log, printed after
    [since] (epoch seconds, cut to whole ones) if given. [`Not_ready] once 30 s
    have passed without it, plus the time of the podman commands under way then.
    [`Stopped]: the container does not run, or Podman cannot say. Raises
    {!Podman.Hung}. *)

val not_ready : string
(** What [`Not_ready] means, in words. *)
