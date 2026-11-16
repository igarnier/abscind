open Lwt.Infix
open Current.Syntax

let ( >>!= ) = Lwt_result.bind

(* [podman [--connection C] ARGS], as an [Lwt_process.command]. *)
let podman ?connection args =
  let connection =
    match connection with None -> [] | Some c -> [ "--connection"; c ]
  in
  ("", Array.of_list (("podman" :: connection) @ args))

let pp_cmd f (_, args) = Fmt.(list ~sep:sp string) f (Array.to_list args)

let connection_json = function None -> `Null | Some c -> `String c
let connection_label = function None -> "local" | Some c -> c
let json_digest json = Yojson.Safe.to_string json

module Resolve_image = struct
  type t = No_context

  let id = "podman-resolve-image"

  module Key = struct
    type t = { connection : string option; tag : string }

    let digest { connection; tag } =
      json_digest
        (`Assoc [ ("connection", connection_json connection); ("tag", `String tag) ])
  end

  module Value = Current.String

  (* "docker.io/library/debian:bookworm-slim" -> "docker.io/library/debian" *)
  let repository tag =
    let start = match String.rindex_opt tag '/' with Some i -> i + 1 | None -> 0 in
    match String.index_from_opt tag start ':' with
    | Some i -> String.sub tag 0 i
    | None -> tag

  let build No_context job { Key.connection; tag } =
    Current.Job.start job ~level:Current.Level.Mostly_harmless >>= fun () ->
    Current.Process.exec ~cancellable:true ~job ~pp_cmd
      (podman ?connection [ "pull"; tag ])
    >>!= fun () ->
    Current.Process.check_output ~cancellable:true ~job ~pp_cmd
      (podman ?connection [ "image"; "inspect"; "--format"; "{{.Digest}}"; tag ])
    >>!= fun digest ->
    let pinned = repository tag ^ "@" ^ String.trim digest in
    Current.Job.log job "%s resolves to %s" tag pinned;
    Lwt.return (Ok pinned)

  let pp f { Key.connection; tag } =
    Fmt.pf f "resolve %s (%s)" tag (connection_label connection)

  let auto_cancel = false
end

module Resolve_ref = struct
  type t = No_context

  let id = "git-ls-remote"

  module Key = struct
    type t = { url : string; gref : string }

    let digest { url; gref } =
      json_digest (`Assoc [ ("url", `String url); ("gref", `String gref) ])
  end

  module Value = Current.String

  let build No_context job { Key.url; gref } =
    Current.Job.start job ~level:Current.Level.Mostly_harmless >>= fun () ->
    Current.Process.check_output ~cancellable:true ~job
      ("", [| "git"; "ls-remote"; url; gref |])
    >>!= fun output ->
    let first_line =
      match String.split_on_char '\n' (String.trim output) with
      | line :: _ -> line
      | [] -> ""
    in
    match String.split_on_char '\t' first_line with
    | hash :: _ when String.length hash = 40 ->
        Current.Job.log job "%s %s is %s" url gref hash;
        Lwt.return (Ok hash)
    | _ -> Lwt.return (Error (`Msg (Fmt.str "%s: no ref %s" url gref)))

  let pp f { Key.url; gref } = Fmt.pf f "git ls-remote %s %s" url gref
  let auto_cancel = false
end

module Build = struct
  type t = No_context

  let id = "podman-build"

  module Key = struct
    type t = {
      commit : Current_git.Commit.t;
      containerfile : string;
      ignorefile : string option;
      context : string;
      build_args : (string * string) list;
      connection : string option;
    }

    let digest { commit; containerfile; ignorefile; context; build_args; connection } =
      json_digest
        (`Assoc
          [
            ("commit", `String (Current_git.Commit.hash commit));
            ("containerfile", `String containerfile);
            ("ignorefile", match ignorefile with None -> `Null | Some f -> `String f);
            ("context", `String context);
            ( "build_args",
              `List (List.map (fun (k, v) -> `String (k ^ "=" ^ v)) build_args) );
            ("connection", connection_json connection);
          ])
  end

  module Value = Current.String

  let build No_context job
      { Key.commit; containerfile; ignorefile; context; build_args; connection } =
    Current.Job.start job ~level:Current.Level.Average >>= fun () ->
    Current_git.with_checkout ~job commit @@ fun dir ->
    let path p = Fpath.(to_string (dir // v p)) in
    let iidfile = Fpath.(to_string (dir / ".podman-iid")) in
    let args =
      [ "build"; "-f"; path containerfile ]
      @ (match ignorefile with None -> [] | Some f -> [ "--ignorefile"; path f ])
      @ List.concat_map (fun (k, v) -> [ "--build-arg"; k ^ "=" ^ v ]) build_args
      @ [ "--iidfile"; iidfile; "--"; path context ]
    in
    Current.Process.exec ~cancellable:true ~job ~pp_cmd (podman ?connection args)
    >>!= fun () ->
    match In_channel.with_open_text iidfile In_channel.input_all with
    | id ->
        let id = String.trim id in
        Current.Job.log job "built image %s" id;
        Lwt.return (Ok id)
    | exception Sys_error e -> Lwt.return (Error (`Msg e))

  let pp f { Key.commit; containerfile; context; connection; _ } =
    Fmt.pf f "podman build -f %s %s at %a (%s)" containerfile context
      Current_git.Commit.pp_short commit (connection_label connection)

  let auto_cancel = true
end

module Tag = struct
  type t = No_context

  let id = "podman-tag"

  module Key = struct
    type t = { connection : string option; tag : string }

    let digest { connection; tag } =
      json_digest
        (`Assoc [ ("connection", connection_json connection); ("tag", `String tag) ])
  end

  module Value = Current.String
  module Outcome = Current.Unit

  let publish No_context job { Key.connection; tag } image =
    Current.Job.start job ~level:Current.Level.Average >>= fun () ->
    Current.Process.exec ~cancellable:true ~job ~pp_cmd
      (podman ?connection [ "tag"; image; tag ])

  let pp f ({ Key.connection; tag }, image) =
    Fmt.pf f "podman tag %s %s (%s)" image tag (connection_label connection)

  let auto_cancel = false
end

module Resolve_image_cache = Current_cache.Make (Resolve_image)
module Resolve_ref_cache = Current_cache.Make (Resolve_ref)
module Build_cache = Current_cache.Make (Build)
module Tag_cache = Current_cache.Output (Tag)

let resolve_image ?schedule ?connection tag =
  Current.component "resolve@ %s@ (%s)" tag (connection_label connection)
  |> let> () = Current.return () in
     Resolve_image_cache.get ?schedule No_context { connection; tag }

let resolve_ref ?schedule ~url gref =
  Current.component "resolve@ %s@ %s" (Filename.basename url) gref
  |> let> () = Current.return () in
     Resolve_ref_cache.get ?schedule No_context { url; gref }

let build ?connection ?ignorefile ~containerfile ~context ~build_args commit =
  Current.component "podman build@ (%s)" (connection_label connection)
  |> let> commit and> build_args in
     Build_cache.get No_context
       { commit; containerfile; ignorefile; context; build_args; connection }

let tag ?connection ~tag image =
  Current.component "podman tag@ %s@ (%s)" tag (connection_label connection)
  |> let> image in
     Tag_cache.set No_context { connection; tag } image
