(** Creating and deleting sandboxes.

    A creation that fails leaves the sandbox's volumes, those it made and
    those it found, and nothing else: with one exception, a container of that
    name made meanwhile by someone else (another control on this Podman),
    where nothing is cleaned up, as it is not ours. *)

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
  ?keep_volumes:bool -> ?container:bool -> ?quiet:bool -> _ Context.ctx -> Spec.Name.t -> unit
(** Removes everything the sandbox owns, each step whatever happened to the
    previous ones. Without [container], only its leftovers (secrets, token),
    never a running container. Does not take the sandbox's lock: to be called
    with it held. *)
