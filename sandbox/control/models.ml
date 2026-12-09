(* An agent's models, as offered to clients (GET /v1/info, the session's
   config options): its aliases first, then what its API lists. *)

type model = { id : string; name : string; other_names : string list; behind_plan : bool }

let to_json m = `Assoc [ ("id", `String m.id); ("name", `String m.name) ]

(* An id or a name as it may be shown: printable, bounded. *)
let printable s = s <> "" && String.length s <= 200 && String.for_all (fun c -> c >= ' ' && c <> '\127') s

(* One page of an Anthropic-style model list ({"data": [{"id",
   "display_name"}…], "has_more", "last_id"}): its models, and the id to
   continue after when there are more. *)
let page_of_json json =
  let member = Json_member.member in
  match member "data" json with
  | Some (`List l) ->
      let models =
        List.filter_map
          (fun m ->
            match (member "id" m, member "display_name" m) with
            | Some (`String id), name when printable id ->
                let name = match name with Some (`String n) when printable n -> n | _ -> id in
                Some { id; name; other_names = []; behind_plan = false }
            | _ -> None)
          l
      in
      let next =
        match (member "has_more" json, member "last_id" json) with
        | Some (`Bool true), Some (`String last) when printable last -> Some last
        | _ -> None
      in
      Ok (models, next)
  | _ -> Error "not a model list"

(* See models.mli. Vibe's own rules: vibe/core/config/layers/model_catalog.py
   (_hide_reasons, _catalog_model_payload). *)
let catalog_of_json json =
  let member = Json_member.member in
  match member "models" json with
  | Some (`List l) ->
      Ok
        (List.filter_map
           (fun m ->
             let provider_ok = match member "provider" m with None | Some `Null | Some (`String "mistral") -> true | _ -> false in
             (* Vibe's ModelRequirement: only {"kind": "higher_plan"}; any
                other requirement makes Vibe drop the entry. *)
             let requires =
               match member "requires" m with
               | None | Some `Null -> `None
               | Some r when member "kind" r = Some (`String "higher_plan") -> `Plan
               | Some _ -> `Unknown
             in
             let tools = Option.bind (member "capabilities" m) (member "function_calling") = Some (`Bool true) in
             match (member "id" m, member "label" m) with
             | Some (`String id), label when printable id && provider_ok && requires <> `Unknown && tools ->
                 let name = match label with Some (`String n) when printable n -> n | _ -> id in
                 let other_names =
                   match member "aliases" m with
                   | Some (`List l) -> List.filter_map (function `String a when printable a && a <> id -> Some a | _ -> None) l
                   | _ -> []
                 in
                 Some { id; name; other_names; behind_plan = requires = `Plan }
             | _ -> None)
           l)
  | _ -> Error "not a model catalog"

(* The aliases, then the API's models not already among them, none behind
   a plan. *)
let merge ~aliases api =
  let aliases = List.map (fun (id, name) -> { id; name; other_names = []; behind_plan = false }) aliases in
  aliases @ List.filter (fun m -> (not m.behind_plan) && not (List.exists (fun a -> a.id = m.id) aliases)) api

(* As Vibe resolves a name: vibe/core/config/_model_aliases.py
   (build_alias_index) and vibe_schema.py (_resolve_model_aliases). *)
let listed ~aliases models name =
  List.mem_assoc name aliases
  ||
  match List.find_opt (fun m -> m.id = name) models with
  | Some m -> not m.behind_plan
  | None -> (
      match List.filter (fun m -> List.mem name m.other_names) models with
      | [ m ] -> not m.behind_plan
      | _ -> false)
