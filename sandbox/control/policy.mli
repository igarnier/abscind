(** Where the sandboxes' part in the egress proxy is kept, and the policy file
    control writes from it.

    The policy is written whole, and only if the proxy's own reader accepts
    it. A sandbox whose files make no valid entry is left out, so denied
    everything, with a problem saying why: never let through. *)

(** {1 Names} *)

val proxy_port : int
val proxy_alias : string
(** The proxy's name on each sandbox's network. *)

val proxy_id : _ Context.ctx -> string
(** Of this control's proxy, from its state directory. *)

val proxy_name : _ Context.ctx -> string
val proxy_out_network : _ Context.ctx -> string
val sandbox_network : Spec.Name.t -> string

val proxy_secret : Spec.Name.t -> string -> string
(** [proxy_secret name var]: the Podman secret for the variable [var] that
    holds the proxy's address and the sandbox's credential there. *)

(** {1 Files} *)

val egress_dir : _ Context.ctx -> string
(** What the proxy mounts. *)

val ca_dir : _ Context.ctx -> string
val ca_in_sandbox : string
val sandbox_ca_file : _ Context.ctx -> Spec.Name.t -> string
val proxy_token_file : _ Context.ctx -> Spec.Name.t -> string
val egress_allow_file : _ Context.ctx -> Spec.Name.t -> string
val egress_terminate_file : _ Context.ctx -> Spec.Name.t -> string
val egress_credential_file : _ Context.ctx -> Spec.Name.t -> string

(** {1 The policy} *)

val write_policy : _ Context.ctx -> (unit, string) result
(** From the sandboxes' directories. On an error nothing is written, and the
    proxy keeps the previous policy. *)
