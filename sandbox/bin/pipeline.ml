(* The image pipeline: builds the agent image (sandbox/Containerfile)
   from the head commit of this repository, on each Podman connection given,
   and tags it localhost/abscind-agent:latest there.

   Inputs, and what makes the image rebuild:
   - the repository's head commit (watched: a new commit rebuilds);
   - the base images, resolved per machine to digests (re-resolved weekly).
   The OCaml dependencies (opam-repository commit, package versions) are
   pinned in agent/deps/, part of the commit: bumping them is a commit.
   Nothing else: an unchanged set of inputs is never rebuilt. *)

module Podman = Current_podman

let weekly = Current_cache.Schedule.v ~valid_for:(Duration.of_day 7) ()

let opam_base_tag = "docker.io/ocaml/opam:debian-12-ocaml-5.3"
let debian_tag = "docker.io/library/debian:bookworm-slim"
(* The default tag: the one control runs, so building it is a deployment
   (Ilias's live control restarts its proxy on it). --tag builds under
   another, to check an image before it becomes :latest. *)
let default_tag = "localhost/abscind-agent:latest"

(* One machine: resolve its base images, build, tag. The interface number
   and the opam-repository commit come from the commit built, not the
   working tree; unreadable, the step fails and nothing is built or tagged
   (B4). The image is labelled with what it was built from (B3): the
   commit, which Podman.build checks out (never a working tree, so the
   label is exact), the opam-repository commit, and the two bases' digests
   it resolved. *)
let image_on ~tag ~repo ~src connection =
  let open Current.Syntax in
  let opam_base = Podman.resolve_image ~schedule:weekly ?connection opam_base_tag in
  let debian = Podman.resolve_image ~schedule:weekly ?connection debian_tag in
  let read f =
    let* commit = src in
    match f ~repo:(Fpath.to_string repo) (Podman.Commit.hash commit) with
    | Ok p -> Current.return p
    | Error e -> Current.fail e
  in
  let protocol = read Protocol_label.at in
  let opam_repository = read Protocol_label.opam_repository_at in
  let build_args =
    let+ opam_base and+ debian and+ protocol and+ opam_repository and+ commit = src in
    [
      ("OPAM_BASE", opam_base);
      ("DEBIAN_BASE", debian);
      ("ABSCIND_PROTOCOL", protocol);
      ("ABSCIND_COMMIT", Podman.Commit.hash commit);
      ("ABSCIND_OPAM_REPOSITORY", opam_repository);
    ]
  in
  Podman.build ?connection ~containerfile:"sandbox/Containerfile"
    ~ignorefile:"sandbox/containerignore" ~context:"agent" ~build_args src
  |> Podman.tag ?connection ~tag

let pipeline ~tag ~repo ~connections () =
  let src = Podman.head_commit repo in
  Current.all (List.map (image_on ~tag ~repo ~src) connections)

let git_toplevel dir =
  let ic =
    Unix.open_process_args_in "git" [| "git"; "-C"; dir; "rev-parse"; "--show-toplevel" |]
  in
  let line = In_channel.input_line ic in
  match (Unix.close_process_in ic, line) with
  | Unix.WEXITED 0, Some top -> Ok top
  | _ -> Error (`Msg (dir ^ " is not in a git repository"))

let main config repo connections tag =
  match git_toplevel repo with
  | Error _ as e -> e
  | Ok repo ->
      let repo = Fpath.v repo in
      let connections =
        match connections with
        | [] -> [ None ]
        | cs -> List.map (fun c -> if c = "local" then None else Some c) cs
      in
      let engine = Current.Engine.create ~config (pipeline ~tag ~repo ~connections) in
      Lwt_main.run (Current.Engine.thread engine)

open Cmdliner

let repo =
  Arg.value
  @@ Arg.opt Arg.dir (Sys.getcwd ())
  @@ Arg.info [ "repo" ] ~docv:"DIR"
       ~doc:"A directory inside the git repository to build (default: the current one)."

let connections =
  Arg.value
  @@ Arg.opt_all Arg.string []
  @@ Arg.info [ "connection" ] ~docv:"NAME"
       ~doc:
         "A Podman connection to build on (see $(b,podman system connection \
          list)); $(b,local) is the local Podman. Repeatable; default: local."

let tag =
  Arg.value
  @@ Arg.opt Arg.string default_tag
  @@ Arg.info [ "tag" ] ~docv:"IMAGE"
       ~doc:
         "The tag to give the image (default: $(b,localhost/abscind-agent:latest), \
          what control runs: tagging it is a deployment). Another tag builds an \
          image to check before it becomes the default."

let () =
  Prometheus_unix.Logging.init ();
  let cmd =
    Cmd.v
      (Cmd.info "pipeline" ~doc:"Build the agent image incrementally with Podman.")
      Term.(
        term_result
          (const main $ Current.Config.cmdliner $ repo $ connections $ tag))
  in
  exit (Cmd.eval cmd)
