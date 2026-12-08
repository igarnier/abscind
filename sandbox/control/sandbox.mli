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

(** A start, of which agentd was not seen ready. *)
type starting =
  | Create of string  (** A creation's: its random value, also in the container's {!creation_label}. *)
  | Resume

val creation_label : string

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
          crash; [None] otherwise, and whenever [state] is [Running]. *)
  starting : starting option;
      (** Its start is under way, or did not finish (Podman hung, control was
          killed): the container may run. Then [state] is [Creating] during a
          creation and [Exited] otherwise, never [Running], and [exit_status] is
          [None]. [None] too for a container that is not the creation's. *)
  sandbox_egress : Egress.label;
  egress_allow : string list;  (** What it may reach, unless [Egress_open]. *)
}

val state_text : state -> string
val suspension_text : suspension -> string
val suspension_of_text : string -> suspension option
(** As in the API; the suspension's file holds the same. *)

val sandbox_json : sandbox -> Yojson.Safe.t
(** The record as the API gives it, its problems included. *)

val parse_container : _ Context.ctx -> Yojson.Safe.t -> (sandbox option, string) result
(** One container of [podman ps --format json]. [Ok None]: its name is not a
    sandbox's. An [Error]: a sandbox's without an Id. *)

val list_sandboxes : _ Context.ctx -> (sandbox list, string) result
val find_sandbox : _ Context.ctx -> Spec.Name.t -> (sandbox option, string) result

val sandbox_dir : _ Context.ctx -> Spec.Name.t -> string
(** Its directory in the state directory, removed with it. *)

val suspended_file : _ Context.ctx -> Spec.Name.t -> string

val write_starting : _ Context.ctx -> Spec.Name.t -> starting -> (unit, string) result
(** Before the container is started. *)

val read_starting : _ Context.ctx -> Spec.Name.t -> starting option
(** What the file says, whoever the container of that name is of. *)

val remove_starting : _ Context.ctx -> Spec.Name.t -> (unit, string) result
(** Once agentd is ready, or the container known to be stopped or gone. None
    there is no error. *)

val token_file : _ Context.ctx -> Spec.Name.t -> string
val read_token : _ Context.ctx -> Spec.Name.t -> (string, string) result
(** The token of its agentd: control's own, never given to a client. *)

val secret_name : Spec.Name.t -> string -> string
(** [secret_name name var]: the Podman secret that holds the spec's secret
    [var]. Every secret of a sandbox has its name as a prefix. *)

val token_secret : Spec.Name.t -> string
