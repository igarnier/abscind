(** The sandboxes' volumes, which can outlive them (DELETE with
    keepVolume). *)

val workspace_volume : Spec.Name.t -> string
val agent_volume : Spec.Name.t -> string
(** The agent's own state (its sessions). *)

val volume_exists : _ Context.ctx -> string -> (bool, string) result
(** {!Podman.exists}. *)

type volumes = {
  v_sandbox : string;
  v_key : string option;
  v_labels : (string * string) list;  (** The client's. *)
  v_names : string list;
}

val volumes_json : volumes -> in_use:bool -> Yojson.Safe.t

val list_volumes : _ Context.ctx -> (volumes list, string) result
(** Kept or in use, grouped by sandbox. Those made before they were labelled
    do not show. *)
