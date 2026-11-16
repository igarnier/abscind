(* The image pipeline: builds the agent image (sandbox/image/Containerfile)
   from the head commit of this repository, on each Podman connection given,
   and tags it localhost/acp-agent:latest there.

   Inputs, and what makes the image rebuild:
   - the repository's head commit (watched: a new commit rebuilds);
   - the base images, resolved per machine to digests (re-resolved weekly);
   - the opam-repository commit (re-resolved weekly).
   Nothing else: an unchanged set of inputs is never rebuilt. *)

module Git = Current_git
module Podman = Current_podman

let weekly = Current_cache.Schedule.v ~valid_for:(Duration.of_day 7) ()

let opam_base_tag = "docker.io/ocaml/opam:debian-12-ocaml-5.3"
let debian_tag = "docker.io/library/debian:bookworm-slim"
let opam_repository = "https://github.com/ocaml/opam-repository.git"
let image_tag = "localhost/acp-agent:latest"

(* One machine: resolve its base images, build, tag. *)
let image_on ~src ~opam_repo connection =
  let open Current.Syntax in
  let opam_base = Podman.resolve_image ~schedule:weekly ?connection opam_base_tag in
  let debian = Podman.resolve_image ~schedule:weekly ?connection debian_tag in
  let build_args =
    let+ opam_base and+ debian and+ opam_repo in
    [
      ("OPAM_BASE", opam_base);
      ("DEBIAN_BASE", debian);
      ("OPAM_REPO_COMMIT", opam_repo);
    ]
  in
  Podman.build ?connection ~containerfile:"sandbox/image/Containerfile"
    ~ignorefile:"sandbox/image/containerignore" ~context:"agent" ~build_args src
  |> Podman.tag ?connection ~tag:image_tag

let pipeline ~repo ~connections () =
  let src = Git.Local.head_commit repo in
  let opam_repo =
    Podman.resolve_ref ~schedule:weekly ~url:opam_repository "refs/heads/master"
  in
  Current.all (List.map (image_on ~src ~opam_repo) connections)

let git_toplevel dir =
  let ic =
    Unix.open_process_args_in "git" [| "git"; "-C"; dir; "rev-parse"; "--show-toplevel" |]
  in
  let line = In_channel.input_line ic in
  match (Unix.close_process_in ic, line) with
  | Unix.WEXITED 0, Some top -> Ok top
  | _ -> Error (`Msg (dir ^ " is not in a git repository"))

let main config mode repo connections =
  match git_toplevel repo with
  | Error _ as e -> e
  | Ok repo ->
      let repo = Git.Local.v (Fpath.v repo) in
      let connections =
        match connections with
        | [] -> [ None ]
        | cs -> List.map (fun c -> if c = "local" then None else Some c) cs
      in
      let engine = Current.Engine.create ~config (pipeline ~repo ~connections) in
      let site =
        Current_web.Site.(v ~has_role:allow_all)
          ~name:"acp-pipeline" (Current_web.routes engine)
      in
      Lwt_main.run
        (Lwt.choose [ Current.Engine.thread engine; Current_web.run ~mode site ])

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

let () =
  Prometheus_unix.Logging.init ();
  let cmd =
    Cmd.v
      (Cmd.info "pipeline" ~doc:"Build the agent image incrementally with Podman.")
      Term.(
        term_result
          (const main $ Current.Config.cmdliner $ Current_web.cmdliner $ repo
         $ connections))
  in
  exit (Cmd.eval cmd)
