(* The sandboxes' volumes, which can outlive them. *)

open Helpers
open Podman

let workspace_volume (name : Spec.Name.t) = (name :> string) ^ "-workspace"
let agent_volume (name : Spec.Name.t) = (name :> string) ^ "-claude"

let volume_exists ctx v = Result.is_ok (podman ctx [ "volume"; "exists"; v ])

(* The volumes of sandboxes, kept or in use, grouped by sandbox. Volumes
   made before they were labelled do not show. *)
type volumes = {
  v_sandbox : string;
  v_key : string option;
  v_labels : (string * string) list;  (** The client's. *)
  v_names : string list;
}

let volumes_json v ~in_use =
  `Assoc
    [
      ("id", `String v.v_sandbox);
      ("key", match v.v_key with Some k -> `String k | None -> `Null);
      ("labels", `Assoc (List.map (fun (k, x) -> (k, `String x)) v.v_labels));
      ("volumes", `List (List.map (fun n -> `String n) v.v_names));
      ("inUse", `Bool in_use);
    ]

let list_volumes ctx =
  match
    podman ctx [ "volume"; "ls"; "--filter"; "label=abscind.volume-of"; "--format"; "json" ]
  with
  | Error _ as e -> e
  | Ok out -> (
      match Yojson.Safe.from_string out with
      | `List l ->
          let one v =
            let labels =
              match member "Labels" v with
              | Some (`Assoc l) ->
                  List.filter_map (function k, `String x -> Some (k, x) | _ -> None) l
              | _ -> []
            in
            match (string_member "Name" v, List.assoc_opt "abscind.volume-of" labels) with
            | Some n, Some sandbox -> Some (sandbox, n, labels)
            | _ -> None
          in
          let entries = List.filter_map one l in
          let sandboxes = List.sort_uniq compare (List.map (fun (s, _, _) -> s) entries) in
          Ok
            (List.map
               (fun sandbox ->
                 let mine = List.filter (fun (s, _, _) -> s = sandbox) entries in
                 let _, _, labels = List.hd mine in
                 {
                   v_sandbox = sandbox;
                   v_key = List.assoc_opt "abscind.key" labels;
                   v_labels =
                     List.sort compare
                       (List.filter (fun (k, _) -> not (Spec.reserved_label k)) labels);
                   v_names = List.sort compare (List.map (fun (_, n, _) -> n) mine);
                 })
               sandboxes)
      | `Null -> Ok []
      | _ -> Error "unexpected output from podman volume ls"
      | exception Yojson.Json_error e -> Error e)
