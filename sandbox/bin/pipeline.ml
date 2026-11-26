(* The image pipeline: builds the agent image (sandbox/Containerfile)
   from the head commit of this repository, on each Podman connection given,
   and tags it localhost/abscind-agent:latest there.

   Inputs, and what makes the image rebuild: the repository's head commit
   only (watched: a new commit rebuilds). The base images are committed by
   digest in sandbox/Containerfile, and the OCaml dependencies
   (opam-repository commit, package versions) in agent/deps/: bumping
   either is a commit (B3). Nothing else: an unchanged commit is never
   rebuilt. Apart from the build, the bases' tags are resolved weekly, to
   say when one has moved past its committed digest (never to rebuild). *)

module Podman = Current_podman

let weekly = Current_cache.Schedule.v ~valid_for:(Duration.of_day 7) ()

let opam_base_tag = "docker.io/ocaml/opam:debian-12-ocaml-5.3"
let debian_tag = "docker.io/library/debian:bookworm-slim"
(* The default tag: the one control runs, so building it is a deployment
   (Ilias's live control restarts its proxy on it). --tag builds under
   another, to check an image before it becomes :latest. *)
let default_tag = "localhost/abscind-agent:latest"

(* What [f ~repo hash] reads at the commit built; its Error fails the step. *)
let at_commit ~repo ~src f =
  let open Current.Syntax in
  let* commit = src in
  match f ~repo:(Fpath.to_string repo) (Podman.Commit.hash commit) with
  | Ok p -> Current.return p
  | Error e -> Current.fail e

(* A base's committed digest against what its tag resolves to now (B3):
   current, moved (a bump to consider: the pinned base gets no fixes until
   then), or not checked (the registry unreachable, say). Logged, as a
   warning unless current; it never fails the pipeline, nor triggers a
   build. *)
let base_freshness ~repo ~src ?connection (name, tag) =
  let open Current.Syntax in
  let committed = Current.catch (at_commit ~repo ~src (Protocol_label.containerfile_base_at name)) in
  let resolved = Current.catch (Podman.resolve_image ~schedule:weekly ?connection tag) in
  (* The digests compared, not the whole references: a repository spelled
     otherwise one day is not a moved base. *)
  let digest r = match String.index_opt r '@' with Some i -> String.sub r (i + 1) (String.length r - i - 1) | None -> r in
  let+ committed and+ resolved in
  match (committed, resolved) with
  | Ok c, Ok r when digest c = digest r -> Logs.info (fun m -> m "bases: %s is current (%s)" tag c)
  | Ok c, Ok r ->
      Logs.warn (fun m ->
          m "bases: %s now resolves to %s; the Containerfile has %s. A bump is a commit (see its comment)" tag r c)
  | Error (`Msg e), _ -> Logs.warn (fun m -> m "bases: %s's committed digest unreadable: %s" name e)
  | Ok c, Error (`Msg e) -> Logs.warn (fun m -> m "bases: could not check %s against %s: %s" tag c e)

let bases = [ ("OPAM_BASE", opam_base_tag); ("DEBIAN_BASE", debian_tag) ]

(* One machine: build, tag. The interface number
   and the opam-repository commit come from the commit built, not the
   working tree; unreadable, the step fails and nothing is built or tagged
   (B4). The image is labelled with what it was built from (B3): the
   commit, which Podman.build checks out (never a working tree, so the
   label is exact), and the opam-repository commit; the bases' digests are
   the Containerfile's own, which it labels itself. *)
let image_on ~tag ~repo ~src connection =
  let open Current.Syntax in
  let protocol = at_commit ~repo ~src Protocol_label.at in
  let opam_repository = at_commit ~repo ~src Protocol_label.opam_repository_at in
  let build_args =
    let+ protocol and+ opam_repository and+ commit = src in
    [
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
  Current.all
    (List.map (image_on ~tag ~repo ~src) connections
    @ List.concat_map (fun connection -> List.map (base_freshness ~repo ~src ?connection) bases) connections)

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
