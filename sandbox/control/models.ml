(* An agent's models, as offered to clients (GET /v1/info, the session's
   config options): its aliases first, then what its API lists. *)

type model = { id : string; name : string }

let to_json m = `Assoc [ ("id", `String m.id); ("name", `String m.name) ]

(* An id or a name as it may be shown: printable, bounded. *)
let printable s = s <> "" && String.length s <= 200 && String.for_all (fun c -> c >= ' ' && c <> '\127') s

(* One page of an Anthropic-style model list ({"data": [{"id",
   "display_name"}…], "has_more", "last_id"}): its models, and the id to
   continue after when there are more. *)
let page_of_json json =
  let member k = function `Assoc l -> List.assoc_opt k l | _ -> None in
  match member "data" json with
  | Some (`List l) ->
      let models =
        List.filter_map
          (fun m ->
            match (member "id" m, member "display_name" m) with
            | Some (`String id), name when printable id ->
                let name = match name with Some (`String n) when printable n -> n | _ -> id in
                Some { id; name }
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

(* The aliases, then the API's models not already among them. *)
let merge ~aliases api =
  let aliases = List.map (fun (id, name) -> { id; name }) aliases in
  aliases @ List.filter (fun m -> not (List.exists (fun a -> a.id = m.id) aliases)) api
