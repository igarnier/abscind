(* What the pipeline reads at the commit it builds, for the image's labels.

   agent/PROTOCOL at a commit: the interface number the agent image is
   labelled with (abscind.protocol), which control compares with its own.
   An Error, not an empty label, when it cannot be read or is not a number:
   an image labelled "" would replace a working latest and be refused by
   control (B4). *)

(* What [git show COMMIT:FILE] gave, for agent/PROTOCOL or
   agent/PROXY_PROTOCOL: its exit status and output. *)
let of_git_show ?(file = "agent/PROTOCOL") status text =
  match status with
  | Unix.WEXITED 0 ->
      let p = String.trim text in
      (* Integers separated by single dots ("1", "1.2"): the form of
         agent/PROTOCOL, which control compares the label with. *)
      let number n = n <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) n in
      if String.length p <= 16 && List.for_all number (String.split_on_char '.' p) then Ok p
      else Error (Printf.sprintf "%s is not an interface number: %S" file p)
  | Unix.WEXITED n -> Error (Printf.sprintf "git show %s: exit %d" file n)
  | Unix.WSIGNALED n | Unix.WSTOPPED n -> Error (Printf.sprintf "git show %s: signal %d" file n)

(* [git show HASH:PATH]: its exit status and output. *)
let show ~repo hash path =
  let ic = Unix.open_process_args_in "git" [| "git"; "-C"; repo; "show"; hash ^ ":" ^ path |] in
  let text = In_channel.input_all ic in
  (Unix.close_process_in ic, text)

let at ~repo hash =
  let status, text = show ~repo hash "agent/PROTOCOL" in
  of_git_show status text

(* The same for the egress proxy's image (abscind.proxy-protocol). *)
let proxy_at ~repo hash =
  let file = "agent/PROXY_PROTOCOL" in
  let status, text = show ~repo hash file in
  of_git_show ~file status text

(* agent/deps/opam-repository at a commit, for the image's label
   abscind.opam-repository (B3): the opam-repository commit its OCaml
   dependencies resolve against. The file's form: one 40-hex commit, after
   "#" comments are dropped (as the Containerfile reads it). An Error when
   it cannot be read or is not that, as for the interface number. *)
let opam_repository_of_git_show status text =
  match status with
  | Unix.WEXITED 0 ->
      let p =
        String.split_on_char '\n' text
        |> List.map (fun l -> match String.index_opt l '#' with Some i -> String.sub l 0 i | None -> l)
        |> String.concat "" |> String.trim
      in
      if String.length p = 40 && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) p then Ok p
      else Error (Printf.sprintf "agent/deps/opam-repository is not a commit: %S" p)
  | Unix.WEXITED n -> Error (Printf.sprintf "git show agent/deps/opam-repository: exit %d" n)
  | Unix.WSIGNALED n | Unix.WSTOPPED n -> Error (Printf.sprintf "git show agent/deps/opam-repository: signal %d" n)

let opam_repository_at ~repo hash =
  let status, text = show ~repo hash "agent/deps/opam-repository" in
  opam_repository_of_git_show status text

(* The default of [ARG NAME=VALUE] in sandbox/Containerfile at a commit: the one
   line that declares NAME with a value. An Error when the line is missing or
   given twice, or when the value is not [ok], described by [form]. *)
let containerfile_arg_of_git_show ~ok ~form name status text =
  match status with
  | Unix.WEXITED 0 -> (
      let prefix = "ARG " ^ name ^ "=" in
      let values =
        String.split_on_char '\n' text
        |> List.filter_map (fun l ->
               let l = String.trim l in
               if String.starts_with ~prefix l then
                 Some (String.trim (String.sub l (String.length prefix) (String.length l - String.length prefix)))
               else None)
      in
      match values with
      | [ v ] when ok v -> Ok v
      | [ v ] -> Error (Printf.sprintf "sandbox/Containerfile: %s is not %s: %S" name form v)
      | [] -> Error (Printf.sprintf "sandbox/Containerfile: no %s=…" (String.trim prefix))
      | _ -> Error (Printf.sprintf "sandbox/Containerfile: %s given a value more than once" name))
  | Unix.WEXITED n -> Error (Printf.sprintf "git show sandbox/Containerfile: exit %d" n)
  | Unix.WSIGNALED n | Unix.WSTOPPED n -> Error (Printf.sprintf "git show sandbox/Containerfile: signal %d" n)

(* A base image's committed digest (B3), REPOSITORY@sha256:DIGEST: for the
   images' labels, and for the pipeline's check that the tag the digest came
   from has not moved since. *)
let digest_ref s =
  match String.index_opt s '@' with
  | Some i ->
      let d = String.sub s (i + 1) (String.length s - i - 1) in
      i > 0
      && String.length d = 7 + 64
      && String.sub d 0 7 = "sha256:"
      && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) (String.sub d 7 64)
  | None -> false

let containerfile_base_of_git_show = containerfile_arg_of_git_show ~ok:digest_ref ~form:"REPOSITORY@sha256:DIGEST"

let containerfile_base_at name ~repo hash =
  let status, text = show ~repo hash "sandbox/Containerfile" in
  containerfile_base_of_git_show name status text

(* An agent's pinned version, for its image's label: at least two numbers
   separated by single dots. *)
let version v =
  let number n = n <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) n in
  match String.split_on_char '.' v with _ :: _ :: _ as l -> List.for_all number l | _ -> false

let containerfile_version_of_git_show = containerfile_arg_of_git_show ~ok:version ~form:"a version (such as 2.1.325)"

let containerfile_version_at name ~repo hash =
  let status, text = show ~repo hash "sandbox/Containerfile" in
  containerfile_version_of_git_show name status text
