(* A sandbox as Podman and control know it: its record, how it is listed, and
   where control keeps what belongs to it. *)

open Helpers
open Context
open Podman
open Problems

let label = "abscind.sandbox"

type state =
  | Creating
  | Running
  | Paused
  | Exited
  | Deleting
  | Other of string  (** A state of Podman's that this control does not know. *)

type suspension = Stop | Pause

(* A start that did not finish: of a creation, with its random value, which is
   also in the container's label [creation_label]; or of a resume. *)
type starting = Create of string | Resume

let creation_label = "abscind.creation"

type sandbox = {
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
          crash; [None] otherwise, and while it runs. *)
  starting : starting option;  (** Its start did not finish, or is under way. *)
  sandbox_egress : Egress.label;
  egress_allow : string list;  (** What it may reach, unless [Egress_open]. *)
}

(* The texts of the API, the label and the file. *)
let state_text = function
  | Creating -> "creating"
  | Running -> "running"
  | Paused -> "paused"
  | Exited -> "exited"
  | Deleting -> "deleting"
  | Other s -> s

let suspension_text = function Stop -> "stop" | Pause -> "pause"
let suspension_of_text = function "stop" -> Some Stop | "pause" -> Some Pause | _ -> None

let sandbox_json s =
  let opt f = function Some x -> f x | None -> `Null in
  `Assoc
    [
      ("id", `String (s.name :> string));
      ("key", opt (fun k -> `String k) s.key);
      ("agent", `String s.agent);
      ("mode", `String (Spec.mode_text s.mode));
      ("image", `String s.image);
      ("labels", `Assoc (List.map (fun (k, v) -> (k, `String v)) s.labels));
      ("placement", `String "local");
      ("state", `String (state_text s.state));
      ("detail", `String s.detail);
      ("exitStatus", opt (fun c -> `Int c) s.exit_status);
      ("egress", `String (Egress.label_text s.sandbox_egress));
      ("egressAllow", `List (List.map (fun h -> `String h) s.egress_allow));
      ("createdAt", `String (iso8601 s.created));
      ("expiresAt", opt (fun t -> `String (iso8601 t)) s.expires);
      ("volumesReused", `Bool s.volumes_reused);
      ("model", match s.start_model with Some m -> `String m | None -> `Null);
      ("suspended", match s.suspended with Some m -> `String (suspension_text m) | None -> `Null);
      ("problems", problems_json s.name);
    ]

let state_of_podman = function
  | "created" | "configured" | "initialized" -> Creating
  | "running" -> Running
  | "paused" -> Paused
  | "stopping" | "exited" | "stopped" -> Exited
  | "removing" -> Deleting
  | other -> Other other

let sandbox_dir ctx (name : Spec.Name.t) = Filename.concat ctx.state_dir (name :> string)

let suspended_file ctx name = Filename.concat (sandbox_dir ctx name) "suspended"

(* The file of a start, in the sandbox's directory: written before [podman run]
   or [podman start], removed once agentd is ready or the container is known
   to be stopped or gone. *)
let starting_file ctx name = Filename.concat (sandbox_dir ctx name) "starting"

let write_starting ctx name s =
  write_private (starting_file ctx name) (match s with Create r -> "create " ^ r | Resume -> "resume")

let read_starting ctx name =
  Option.map
    (fun text ->
      match String.split_on_char ' ' (String.trim text) with [ "create"; r ] -> Create r | _ -> Resume)
    (read_file (starting_file ctx name))

let remove_starting ctx name = Files.remove (starting_file ctx name)

let parse_container ctx c =
  let name =
    match member "Names" c with Some (`List (`String n :: _)) -> Spec.Name.of_string n | _ -> None
  in
  let labels =
    match member "Labels" c with
    | Some (`Assoc l) ->
        List.filter_map (function k, `String v -> Some (k, v) | _ -> None) l
    | _ -> []
  in
  let ours k = List.assoc_opt k labels in
  let port =
    match member "Ports" c with
    | Some (`List ports) ->
        List.find_map
          (fun p ->
            match (member "container_port" p, member "host_port" p) with
            | Some (`Int 8787), Some (`Int h) -> Some h
            | _ -> None)
          ports
    | _ -> None
  in
  (* A name that is not a sandbox's: not a container of control's making.
     A named container without an Id is output this code does not know:
     an error, rather than an Id that would equal another's. *)
  match (name, string_member "Id" c) with
  | None, _ -> Ok None
  | Some _, None -> Error "podman ps: a container without an Id"
  | Some name, Some container_id ->
      let podman_state = Option.value (string_member "State" c) ~default:"unknown" in
      let detail = Option.value (string_member "Status" c) ~default:"" in
      (* A creation's file is about the container that has its value: one
         without it is someone else's (another control on this Podman). *)
      let starting =
        match read_starting ctx name with Some (Create r) when ours creation_label <> Some r -> None | s -> s
      in
      (* A container Podman created but that is not being created by us
         (e.g. control stopped halfway) will never start on its own. One whose
         agentd was never seen ready is not a running sandbox, whatever Podman
         says. *)
      let state, detail =
        match (Hashtbl.mem ctx.creating name, starting, state_of_podman podman_state) with
        | true, _, _ -> (Creating, detail)
        | false, Some _, _ -> (Exited, "its start did not finish")
        | false, None, Creating -> (Exited, "never started")
        | false, None, state -> (state, detail)
      in
      Ok (Some {
        name;
        container_id;
        key = ours "abscind.key";
        agent =
          (match ours "abscind.agent" with
          | Some a -> a
          | None -> Option.value (ours "abscind.adapter") ~default:"?");
        mode = Option.value (Option.bind (ours "abscind.mode") Spec.mode_of_text) ~default:Spec.Http;
        image = Option.value (string_member "Image" c) ~default:"";
        labels =
          List.sort compare
            (List.filter (fun (k, _) -> not (Spec.reserved_label k)) labels);
        fingerprint = ours "abscind.spec";
        state;
        detail;
        exit_status =
          (match (state, starting, member "ExitCode" c) with
          | Exited, None, Some (`Int code) -> Some code
          | _ -> None);
        created = (match member "Created" c with Some (`Int t) -> float_of_int t | _ -> 0.0);
        expires = Option.bind (ours "abscind.expires-at") Float.of_string_opt;
        port;
        volumes_reused = ours "abscind.volumes-reused" = Some "true";
        start_model = ours "abscind.model";
        (* Labels cannot change after creation: a file in its directory. It is
           written before the container stops, and stays after a suspend that
           did not finish: a sandbox that runs is not set aside. *)
        suspended =
          (if state = Running then None
           else Option.bind (read_file (suspended_file ctx name)) suspension_of_text);
        starting;
        sandbox_egress = Option.fold ~none:Egress.Egress_open ~some:Egress.label_of_text (ours "abscind.egress");
        egress_allow =
          (match ours "abscind.egress-allow" with
          | Some "" | None -> []
          | Some l -> String.split_on_char ',' l);
      })

let list_sandboxes ctx =
  match podman ctx [ "ps"; "--all"; "--filter"; "label=" ^ label; "--format"; "json" ] with
  | Error _ as e -> e
  | Ok out -> (
      match Yojson.Safe.from_string out with
      | `List containers ->
          List.fold_right
            (fun c acc ->
              match (parse_container ctx c, acc) with
              | Error e, _ | _, Error e -> Error e
              | Ok None, acc -> acc
              | Ok (Some s), Ok l -> Ok (s :: l))
            containers (Ok [])
      | `Null -> Ok []
      | _ -> Error "unexpected output from podman ps"
      | exception Yojson.Json_error e -> Error e)

let find_sandbox ctx name =
  match list_sandboxes ctx with
  | Error _ as e -> e
  | Ok sandboxes -> Ok (List.find_opt (fun s -> s.name = name) sandboxes)

let token_file ctx name = Filename.concat (sandbox_dir ctx name) "token"

let read_token ctx (name : Spec.Name.t) =
  match In_channel.with_open_bin (token_file ctx name) In_channel.input_all with
  | t -> Ok (String.trim t)
  | exception Sys_error _ -> Error ("no token for " ^ (name :> string))

(* Every Podman secret of sandbox NAME is called NAME-…; sandbox names
   have a fixed length, so the prefix belongs to it alone. *)
let secret_name (name : Spec.Name.t) var = (name :> string) ^ "-secret-" ^ var
let token_secret (name : Spec.Name.t) = (name :> string) ^ "-token"
