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

(* [contains s sub]: whether [sub] occurs in [s]. *)
let contains s sub =
  let n = String.length s and m = String.length sub in
  let rec at i = i + m <= n && (String.sub s i m = sub || at (i + 1)) in
  m > 0 && at 0

(* --- The local repository, through the git command ---------------------

   What the image is built from: a commit of a local repository, followed
   by its HEAD and checked out clean for the build (OCurrent's current_git
   did this; it caps mirage-crypto below 1.0, which the egress proxy's TLS
   needs). *)

module Commit = struct
  type t = { repo : Fpath.t; hash : string }

  let hash t = t.hash
  let pp_short f t = Fmt.string f (String.sub t.hash 0 (min 8 (String.length t.hash)))
end

let is_hash s = String.length s = 40 && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) s

let head_commit ?(interval = 10.0) repo =
  (* The value last read, given again while HEAD is unchanged: the same
     value, whatever equality the engine uses on it. *)
  let last = ref None in
  let read () =
    Lwt.catch
      (fun () ->
        Lwt_process.pread
          ("git", [| "git"; "-C"; Fpath.to_string repo; "rev-parse"; "--verify"; "--quiet"; "HEAD^{commit}" |])
        >|= fun out ->
        let hash = String.trim out in
        if is_hash hash then (
          match !last with
          | Some (c : Commit.t) when c.hash = hash -> Ok c
          | _ ->
              let c = { Commit.repo; hash } in
              last := Some c;
              Ok c)
        else Error (`Msg (Fmt.str "%a: no HEAD commit" Fpath.pp repo)))
      (fun e -> Lwt.return (Error (`Msg (Printexc.to_string e))))
  in
  (* HEAD read again every [interval] seconds: a new commit is a new value,
     the same one changes nothing downstream (its builds are cached). *)
  let watch refresh =
    let stopped = ref false in
    let rec loop () =
      Lwt_unix.sleep interval >>= fun () ->
      if !stopped then Lwt.return_unit
      else (
        refresh ();
        loop ())
    in
    Lwt.async loop;
    Lwt.return (fun () ->
        stopped := true;
        Lwt.return_unit)
  in
  let pp f = Fmt.pf f "HEAD of %a" Fpath.pp repo in
  let monitor = Current.Monitor.create ~read ~watch ~pp in
  Current.component "HEAD" |> let> () = Current.return () in Current.Monitor.get monitor

(* [f dir] with [commit]'s tree in a fresh directory, removed afterwards:
   only what is committed, never the working tree's other files. *)
let with_checkout ~job (commit : Commit.t) f =
  let dir = Filename.temp_dir "abscind-build-" "" in
  Lwt.finalize
    (fun () ->
      Current.Process.exec ~cancellable:true ~job
        ( "",
          [|
            "bash"; "-c"; {|set -o pipefail; git -C "$1" archive --format=tar "$2" | tar -x -C "$3"|};
            "bash"; Fpath.to_string commit.repo; commit.hash; dir;
          |] )
      >>!= fun () -> f (Fpath.v dir))
    (fun () -> Lwt_process.exec ("rm", [| "rm"; "-rf"; dir |]) >|= ignore)

(* Which repository digest of an image is the index it was pulled
   through (B3): a pure decision on what `podman manifest inspect` said of
   each, so that it can be tested. *)
module Index = struct
  type candidate =
    | Index_listing  (** An index that lists the image. *)
    | Index_other  (** An index that does not. *)
    | Single  (** Refused as a single image: not an index. *)
    | Failed of string  (** Anything else: the registry, the network… *)

  (* Podman's refusal of a single image (podman 5): "…: Treating single
     images as manifest lists is not implemented". Any other failure,
     whatever it says, is Failed: unsure is never "not an index". *)
  let single_image_refusal = "Treating single images as manifest lists is not implemented"

  let classify ~own ~status ~stdout ~stderr =
    if status = 0 then (
      match Yojson.Safe.from_string stdout with
      | `Assoc fields when List.mem_assoc "manifests" fields ->
          if contains stdout own then Index_listing else Index_other
      | _ -> Failed "not a manifest list"
      | exception Yojson.Json_error e -> Failed ("not JSON: " ^ e))
    else if contains stderr single_image_refusal then Single
    else Failed (Printf.sprintf "exit %d: %s" status (String.trim stderr))

  let describe = function
    | Index_listing -> "an index listing the image"
    | Index_other -> "an index not listing it"
    | Single -> "a single image"
    | Failed e -> "could not inspect: " ^ e

  (* [`Index (d, others)]: the first index listing the image, and any
     others that do too (then which one the tag names is not determined).
     [`No_index] only when every candidate was refused as a single image
     or is an index not listing it, or there are none. Any failure, with
     no index found: an Error, never a fallback, so that an unreachable
     registry is not taken for a tag that moved. *)
  let choose candidates =
    match List.filter_map (fun (d, c) -> if c = Index_listing then Some d else None) candidates with
    | d :: others -> Ok (`Index (d, others))
    | [] -> (
        match List.filter_map (function _, Failed e -> Some e | _ -> None) candidates with
        | [] -> Ok `No_index
        | e :: _ -> Error e)
end

(* Seconds a `podman manifest inspect` may take. *)
let inspect_timeout = 60.0

module Resolve_image = struct
  type t = No_context

  (* Not "podman-resolve-image": its cached values, from before B3c, are
     one architecture's digests, not an index's. *)
  let id = "podman-resolve-index"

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

  (* The tag's multi-architecture index, as REPOSITORY@sha256:…: what the
     Containerfile commits (B3), so that one commit builds on every
     architecture. After the pull, the image's repository digests include
     the index it came through; each is inspected (`podman manifest
     inspect`, which asks the registry) and the decision is
     [Index.choose]'s. *)
  let build No_context job { Key.connection; tag } =
    Current.Job.start job ~level:Current.Level.Mostly_harmless >>= fun () ->
    Current.Process.exec ~cancellable:true ~job ~pp_cmd
      (podman ?connection [ "pull"; tag ])
    >>!= fun () ->
    Current.Process.check_output ~cancellable:true ~job ~pp_cmd
      (podman ?connection
         [ "image"; "inspect"; "--format"; "{{.Digest}} {{range .RepoDigests}}{{.}} {{end}}"; tag ])
    >>!= fun out ->
    match String.split_on_char ' ' (String.trim out) |> List.filter (( <> ) "") with
    | [] -> Lwt.return (Error (`Msg (tag ^ ": no digest")))
    | own :: repo_digests -> (
        let inspect d =
          let cmd = podman ?connection [ "manifest"; "inspect"; d ] in
          Current.Job.log job "%a" pp_cmd cmd;
          (* A deadline: an inspection that hangs (the registry half there)
             must not hold a --once run for ever; timed out, it is a failure,
             which [Index.choose] never takes for "no index". *)
          Lwt.catch
            (fun () ->
              Lwt_unix.with_timeout inspect_timeout (fun () ->
                  Lwt_process.with_process_full ~timeout:inspect_timeout cmd (fun p ->
                      Lwt.both (Lwt_io.read p#stdout) (Lwt_io.read p#stderr) >>= fun (stdout, stderr) ->
                      p#status >|= fun status ->
                      let status = match status with Unix.WEXITED n -> n | _ -> -1 in
                      (d, Index.classify ~own ~status ~stdout ~stderr))))
            (function
              | Lwt_unix.Timeout -> Lwt.return (d, Index.Failed (Printf.sprintf "timed out after %gs" inspect_timeout))
              | e -> Lwt.return (d, Index.Failed (Printexc.to_string e)))
        in
        Lwt_list.map_s inspect (List.sort_uniq compare repo_digests) >|= fun candidates ->
        List.iter (fun (d, c) -> Current.Job.log job "%s: %s" d (Index.describe c)) candidates;
        match Index.choose candidates with
        | Ok (`Index (d, [])) ->
            Current.Job.log job "%s resolves to the index %s" tag d;
            Ok d
        | Ok (`Index (d, others)) ->
            Current.Job.log job
              "%s resolves to the index %s, but %s list(s) the image too: which one the tag names now is not \
               determined (an index republished for other architectures?)"
              tag d (String.concat ", " others);
            Ok d
        | Ok `No_index ->
            let pinned = repository tag ^ "@" ^ own in
            Current.Job.log job "%s has no index: %s (one architecture's image)" tag pinned;
            Ok pinned
        | Error e -> Error (`Msg (Fmt.str "%s: could not tell its index: %s" tag e)))

  let pp f { Key.connection; tag } =
    Fmt.pf f "resolve %s (%s)" tag (connection_label connection)

  let auto_cancel = false
end

module Build = struct
  type t = No_context

  let id = "podman-build"

  (* One build at a time on each connection: the images share stages, and
     two builds at once would each compile the same dependencies. *)
  let pools = Hashtbl.create 2

  let pool connection =
    match Hashtbl.find_opt pools connection with
    | Some p -> p
    | None ->
        let p = Current.Pool.create ~label:("podman-build-" ^ Option.value connection ~default:"local") 1 in
        Hashtbl.replace pools connection p;
        p

  module Key = struct
    type t = {
      commit : Commit.t;
      containerfile : string;
      ignorefile : string option;
      context : string;
      target : string option;
      build_args : (string * string) list;
      labels : (string * string) list;
      connection : string option;
    }

    let digest { commit; containerfile; ignorefile; context; target; build_args; labels; connection } =
      let pairs l = `List (List.map (fun (k, v) -> `String (k ^ "=" ^ v)) l) in
      json_digest
        (`Assoc
          [
            ("commit", `String (Commit.hash commit));
            ("containerfile", `String containerfile);
            ("ignorefile", match ignorefile with None -> `Null | Some f -> `String f);
            ("context", `String context);
            ("target", match target with None -> `Null | Some t -> `String t);
            ("build_args", pairs build_args);
            ("labels", pairs labels);
            ("connection", connection_json connection);
          ])
  end

  module Value = Current.String

  let build No_context job
      { Key.commit; containerfile; ignorefile; context; target; build_args; labels; connection } =
    Current.Job.start_with job ~pool:(pool connection) ~level:Current.Level.Average >>= fun () ->
    with_checkout ~job commit @@ fun dir ->
    let path p = Fpath.(to_string (dir // v p)) in
    let iidfile = Fpath.(to_string (dir / ".podman-iid")) in
    let args =
      [ "build"; "-f"; path containerfile ]
      @ (match ignorefile with None -> [] | Some f -> [ "--ignorefile"; path f ])
      @ (match target with None -> [] | Some t -> [ "--target"; t ])
      @ List.concat_map (fun (k, v) -> [ "--build-arg"; k ^ "=" ^ v ]) build_args
      @ List.concat_map (fun (k, v) -> [ "--label"; k ^ "=" ^ v ]) labels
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

  let pp f { Key.commit; containerfile; context; target; connection; _ } =
    Fmt.pf f "podman build -f %s%a %s at %a (%s)" containerfile
      Fmt.(option (any " --target " ++ string)) target context
      Commit.pp_short commit (connection_label connection)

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
module Build_cache = Current_cache.Make (Build)
module Tag_cache = Current_cache.Output (Tag)

let resolve_image ?schedule ?connection tag =
  Current.component "resolve@ %s@ (%s)" tag (connection_label connection)
  |> let> () = Current.return () in
     Resolve_image_cache.get ?schedule No_context { connection; tag }

let build ?connection ?ignorefile ?target ~containerfile ~context ~build_args ~labels commit =
  Current.component "podman build%a@ (%s)" Fmt.(option (sp ++ string)) target (connection_label connection)
  |> let> commit and> build_args and> labels in
     Build_cache.get No_context
       { commit; containerfile; ignorefile; context; target; build_args; labels; connection }

let tag ?connection ~tag image =
  Current.component "podman tag@ %s@ (%s)" tag (connection_label connection)
  |> let> image in
     Tag_cache.set No_context { connection; tag } image

let build_op = Build.id
let tag_op = Tag.id
let resolve_op = Resolve_image.id
