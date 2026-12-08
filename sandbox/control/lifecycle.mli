(** Creating and deleting sandboxes.

    A creation that fails or raises leaves nothing behind but the volumes it
    found; both operations run under the sandbox's lock. *)

type put_result =
  | Created of Sandbox.sandbox
  | Existing of Sandbox.sandbox
  | Conflict of string * Sandbox.sandbox option
  | Invalid of string
  | Egress_refused of string  (** egress.require: why it would not be "allowlist". *)
  | Image_refused of string  (** The image speaks another interface (agent/PROTOCOL). *)
  | Failed of string

val put_sandbox : _ Context.ctx -> key:string -> Spec.t -> put_result
(** Creates the sandbox of [key] unless it exists. *)

val delete_sandbox :
  ?keep_volumes:bool -> ?container:bool -> ?quiet:bool -> _ Context.ctx -> Spec.Name.t -> unit
(** Removes everything the sandbox owns, each step whatever happened to the
    previous ones. Without [container], only its leftovers (secrets, token),
    never a running container. *)
