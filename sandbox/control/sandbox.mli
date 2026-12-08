(** A sandbox as Podman and control know it: its record, how it is listed,
    and where control keeps what belongs to it.

    Podman is the only store: a record is read from [podman ps] each time,
    never kept. A container whose output this code does not understand makes
    the listing an error, not a shorter list. *)

val label : string
(** The label of every sandbox's container. *)

type sandbox = {
  name : string;
  container_id : string;  (** Podman's: a sandbox made again for the same key has another. *)
  key : string option;  (** None for sandboxes made before keys existed. *)
  agent : string;
  mode : string;  (** [http] or [relay]. *)
  image : string;
  labels : (string * string) list;  (** The client's, without ours. *)
  fingerprint : string option;
  state : string;  (** creating, running, paused, exited, deleting; open. *)
  detail : string;  (** Podman's human-readable status. *)
  exit_status : int option;
  created : float;
  expires : float option;
  port : int option;  (** agentd's port on the host's loopback. *)
  volumes_reused : bool;  (** Its volumes were kept from an earlier sandbox. *)
  start_model : string option;  (** The spec's [model]: what its sessions start on. *)
  suspended : string option;
      (** ["stop"] or ["pause"]: set aside on purpose (suspend), so that a
          client can tell it from a crash; [None] otherwise. *)
  sandbox_egress : string;  (** ["hosts"], or ["open"] for older sandboxes. *)
  egress_allow : string list;  (** With ["hosts"], what it may reach. *)
}

val sandbox_json : sandbox -> Yojson.Safe.t
(** The record as the API gives it, its problems included. *)

val list_sandboxes : _ Context.ctx -> (sandbox list, string) result
val find_sandbox : _ Context.ctx -> string -> (sandbox option, string) result

val sandbox_dir : _ Context.ctx -> string -> string
(** Its directory in the state directory, removed with it. *)

val token_file : _ Context.ctx -> string -> string
val read_token : _ Context.ctx -> string -> (string, string) result
(** The token of its agentd: control's own, never given to a client. *)

val secret_name : string -> string -> string
(** [secret_name name var]: the Podman secret that holds the spec's secret
    [var]. Every secret of a sandbox has its name as a prefix. *)

val token_secret : string -> string
