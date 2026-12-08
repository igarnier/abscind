(* The images: the sandboxes' and the egress proxy's, checked before they are
   used, and listed for the API. *)

open Helpers
open Context
open Podman

let image_id ctx image =
  Result.map String.trim (podman ctx [ "image"; "inspect"; "--format"; "{{.Id}}"; image ])

(* An image's label [l], if it has one. *)
let image_label ctx image l =
  match podman ctx [ "image"; "inspect"; "--format"; Printf.sprintf "{{index .Config.Labels %S}}" l; image ] with
  | Ok out -> ( match String.trim out with "" | "<no value>" -> None | n -> Some n)
  | Error _ -> None

let image_exists ctx image = Result.is_ok (podman ctx [ "image"; "exists"; image ])

(* The interface number an image's agentd speaks (from agent/PROTOCOL), if
   it has one; and the one an egress proxy's speaks (agent/PROXY_PROTOCOL:
   its options and files, its readiness line and facts). Two numbers, so
   that a change of one interface neither restarts the proxy for nothing
   nor refuses the agent images. *)
let image_protocol ctx image = image_label ctx image "abscind.protocol"
let proxy_label = "abscind.proxy-protocol"
let proxy_image_protocol ctx = image_label ctx ctx.proxy_image proxy_label

(* Control and an image must speak the same interface (the flags, files and
   variables control gives the image's agentd): an image built from another
   commit's agent/PROTOCOL is refused, naming both. *)
let check_image ctx image =
  match image_protocol ctx image with
  | Some n when n = Protocol.number -> Ok ()
  | Some n ->
      Error
        (Printf.sprintf
           "image %s speaks interface %s; this control speaks interface %s: rebuild one of them from the same \
            commit (the image with the pipeline or, if it derives from abscind's image, on the current one)"
           image n Protocol.number)
  | None ->
      Error
        (Printf.sprintf
           "image %s has no abscind.protocol label (built before version checks, or by hand without \
            --build-arg ABSCIND_PROTOCOL): this control needs interface %s; rebuild it with the pipeline (or, \
            if it derives from abscind's image, on the current one)"
           image Protocol.number)

let check_proxy_image ctx =
  let image = ctx.proxy_image in
  if not (image_exists ctx image) then
    Error (Printf.sprintf "the egress proxy's image %s not found: build it with the pipeline (sandbox/)" image)
  else
    match proxy_image_protocol ctx with
    | Some n when n = Protocol.proxy_number -> Ok ()
    | Some n ->
        Error
          (Printf.sprintf
             "the egress proxy's image %s speaks interface %s; this control speaks interface %s: rebuild one of them \
              from the same commit (the image with the pipeline)"
             image n Protocol.proxy_number)
    | None ->
        Error
          (Printf.sprintf
             "%s is not an egress proxy's image (it has no %s label): build localhost/abscind-proxy with the pipeline"
             image proxy_label)

let list_images ctx =
  match podman ctx [ "images"; "--format"; "json" ] with
  | Error _ as e -> e
  | Ok out -> (
      match Yojson.Safe.from_string out with
      | `List images ->
          Ok
            (List.filter_map
               (fun i ->
                 let names =
                   match member "Names" i with
                   | Some (`List l) -> List.filter_map (function `String s -> Some s | _ -> None) l
                   | _ -> []
                 in
                 (* Not the egress proxy's: no sandbox starts from it. *)
                 let proxy =
                   match member "Labels" i with Some (`Assoc l) -> List.mem_assoc proxy_label l | _ -> false
                 in
                 let ours =
                   if proxy then [] else List.filter (String.starts_with ~prefix:"localhost/abscind-") names
                 in
                 match (ours, string_member "Digest" i) with
                 | [], _ | _, None -> None
                 | first :: _, Some digest ->
                     let repo =
                       match String.rindex_opt first ':' with
                       | Some j when not (String.contains (String.sub first j (String.length first - j)) '/') ->
                           String.sub first 0 j
                       | _ -> first
                     in
                     Some
                       (`Assoc
                         [
                           ("ref", `String (repo ^ "@" ^ digest));
                           ("names", `List (List.map (fun n -> `String n) ours));
                           ("id", `String (Option.value (string_member "Id" i) ~default:""));
                           ( "createdAt",
                             match member "Created" i with
                             | Some (`Int t) -> `String (iso8601 (float_of_int t))
                             | _ -> `Null );
                         ]))
               images)
      | `Null -> Ok []
      | _ -> Error "unexpected output from podman images"
      | exception Yojson.Json_error e -> Error e)
