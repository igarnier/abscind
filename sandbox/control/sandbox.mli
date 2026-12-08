(** A sandbox as Podman and control know it: its record, how it is listed,
    and where control keeps what belongs to it.

    Podman is the only store: a record is read from [podman ps] each time,
    never kept. A container whose output this code does not understand makes
    the listing an error, not a shorter list. *)

val label : string
(** The label of every sandbox's container. *)

type state =
  | Creating
  | Running
  | Paused
  | Exited
  | Deleting
  | Other of string  (** A state of Podman's that this control does not know. *)

type suspension = Stop | Pause

type sandbox_egress =
  | Egress_open
      (** Made before the egress proxy, or with a label that this control does
          not know. Control raises no "proxy-down" or "proxy-dns" on it. *)
  | Egress_hosts
  | Egress_allowlist

type sandbox = private {
  name : Spec.Name.t;
  container_id : string;  (** Podman's: a sandbox made again for the same key has another. *)
  key : string option;  (** [None]: the container has no such label. *)
  agent : string;
  mode : Spec.mode;
  image : string;
  labels : (string * string) list;  (** The client's, without ours. *)
  fingerprint : string option;
  state : state;
  detail : string;  (** Podman's human-readable status. *)
  exit_status : int option;
  created : float;
  expires : float option;
  port : int option;  (** agentd's port on the host's loopback. *)
  volumes_reused : bool;  (** Its volumes were kept from an earlier sandbox. *)
  start_model : string option;  (** The spec's [model]: what its sessions start on. *)
  suspended : suspension option;
      (** Set aside on purpose (suspend), so that a client can tell it from a
          crash; [None] otherwise. *)
  sandbox_egress : sandbox_egress;
  egress_allow : string list;  (** What it may reach, unless [Egress_open]. *)
}

val state_text : state -> string
val suspension_text : suspension -> string
val suspension_of_text : string -> suspension option
(** As in the API; the suspension's file holds the same. *)

val sandbox_json : sandbox -> Yojson.Safe.t
(** The record as the API gives it, its problems included. *)

val list_sandboxes : _ Context.ctx -> (sandbox list, string) result
val find_sandbox : _ Context.ctx -> Spec.Name.t -> (sandbox option, string) result

val sandbox_dir : _ Context.ctx -> Spec.Name.t -> string
(** Its directory in the state directory, removed with it. *)

val token_file : _ Context.ctx -> Spec.Name.t -> string
val read_token : _ Context.ctx -> Spec.Name.t -> (string, string) result
(** The token of its agentd: control's own, never given to a client. *)

val secret_name : Spec.Name.t -> string -> string
(** [secret_name name var]: the Podman secret that holds the spec's secret
    [var]. Every secret of a sandbox has its name as a prefix. *)

val token_secret : Spec.Name.t -> string
