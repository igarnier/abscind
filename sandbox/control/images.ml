(* The images: the sandboxes' and the egress proxy's, checked before they are
   used, and listed for the API. *)

open Helpers
open Context
open Podman

let image_id ctx image =
  Result.map String.trim (podman ctx [ "image"; "inspect"; "--format"; "{{.Id}}"; image ])

(* An image's label [l], if it has one; an Error if Podman cannot say. *)
let image_label ctx image l =
  match podman ctx [ "image"; "inspect"; "--format"; Printf.sprintf "{{index .Config.Labels %S}}" l; image ] with
  | Ok out -> Ok (match String.trim out with "" | "<no value>" -> None | n -> Some n)
  | Error e -> Error (Printf.sprintf "reading the label %s of image %s: %s" l image e)

let image_exists ctx image = exists ctx `Image image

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
   commit's agent/PROTOCOL is refused, naming both. And an image without the
   spec's agent would make a sandbox whose agent cannot start. Each label is
   read once; one that cannot be read refuses nothing and accepts nothing. *)
let check_image ctx image (a : Agent.t) =
  let ( let* ) = Result.bind in
  let read r = Result.map_error (fun e -> `Unreadable e) r in
  let* protocol = read (image_protocol ctx image) in
  let* () =
    match protocol with
    | Some n when n = Protocol.number -> Ok ()
    | Some n ->
        Error
          (`Interface
            (Printf.sprintf
               "image %s speaks interface %s; this control speaks interface %s: rebuild one of them from the same \
                commit (the image with the pipeline or, if it derives from abscind's image, on the current one)"
               image n Protocol.number))
    | None ->
        Error
          (`Interface
            (Printf.sprintf
               "image %s has no abscind.protocol label (built before version checks, or by hand without \
                --label abscind.protocol=…): this control needs interface %s; rebuild it with the pipeline (or, \
                if it derives from abscind's image, on the current one)"
               image Protocol.number))
  in
  let label = read (image_label ctx image Agent.image_label) in
  let* has = Agent.in_image ~protocol:Protocol.number ~label a in
  if has then Ok ()
  else
    Error
      (`Lacks_agent
        (Printf.sprintf "%s: the %s agent needs an image that has it, such as its default, %s"
           (match label with
           | Ok (Some l) -> Printf.sprintf "image %s has %s" image (String.concat ", " (Agent.of_label l))
           | Ok None | Error _ -> Printf.sprintf "image %s does not say which agents it has (no %s label)" image Agent.image_label)
           a.name (agent_image ctx a)))

let check_proxy_image ctx =
  let image = ctx.proxy_image in
  match image_exists ctx image with
  | Error _ as e -> e
  | Ok false -> Error (Printf.sprintf "the egress proxy's image %s not found: build it with the pipeline (sandbox/)" image)
  | Ok true -> (
    match proxy_image_protocol ctx with
    | Error _ as e -> e
    | Ok (Some n) when n = Protocol.proxy_number -> Ok ()
    | Ok (Some n) ->
        Error
          (Printf.sprintf
             "the egress proxy's image %s speaks interface %s; this control speaks interface %s: rebuild one of them \
              from the same commit (the image with the pipeline)"
             image n Protocol.proxy_number)
    | Ok None ->
        Error
          (Printf.sprintf
             "%s is not an egress proxy's image (it has no %s label): build localhost/abscind-proxy with the pipeline"
             image proxy_label))

let list_images ctx =
  match podman ctx [ "images"; "--format"; "json" ] with
  | Error _ as e -> e
  | Ok out -> (
      match Yojson.Safe.from_string out with
      | `List images ->
          (* Podman lists one once per tag, with all its names each time. *)
          let seen = Hashtbl.create 16 in
          let first i =
            match string_member "Id" i with
            | None -> true
            | Some id -> if Hashtbl.mem seen id then false else (Hashtbl.add seen id (); true)
          in
          let images = List.filter first images in
          Ok
            (List.filter_map
               (fun i ->
                 let names =
                   match member "Names" i with
                   | Some (`List l) -> List.filter_map (function `String s -> Some s | _ -> None) l
                   | _ -> []
                 in
                 (* Not the egress proxy's: no sandbox starts from it. *)
                 let labels = match member "Labels" i with Some (`Assoc l) -> l | _ -> [] in
                 let proxy = List.mem_assoc proxy_label labels in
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
                           ( "agents",
                             match List.assoc_opt Agent.image_label labels with
                             | Some (`String l) when l <> "" -> `List (List.map (fun a -> `String a) (Agent.of_label l))
                             | _ -> `Null );
                           ( "createdAt",
                             match member "Created" i with
                             | Some (`Int t) -> `String (iso8601 (float_of_int t))
                             | _ -> `Null );
                         ]))
               images)
      | `Null -> Ok []
      | _ -> Error "unexpected output from podman images"
      | exception Yojson.Json_error e -> Error e)
