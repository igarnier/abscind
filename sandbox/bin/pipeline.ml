(* The image pipeline: builds the agent image (sandbox/Containerfile)
   from the head commit of this repository, on each Podman connection given,
   and tags it localhost/abscind-agent:latest there.

   Inputs, and what makes the image rebuild: the repository's head commit
   only (watched: a new commit rebuilds). The base images are committed by
   digest in sandbox/Containerfile, and the OCaml dependencies
   (opam-repository commit, package versions) in agent/deps/: bumping
   either is a commit (B3). Nothing else: an unchanged commit is never
   rebuilt. Apart from the build, the bases' tags are resolved weekly, to
   say when one has moved past its committed digest (never to rebuild).

   --once runs until every component has settled and prints a summary;
   without it the pipeline keeps watching. Either way, at start, what
   OCurrent would restore as settled is checked first (Pipeline_state:
   failures retried, tags redone, builds whose image is gone rebuilt),
   and one pipeline at a time holds var/ (B1). *)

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

(* What each component last was, by name: what --once waits for and
   reports (B1). Filled through [Current.state], which is a value however
   the component ends, so nothing here depends on how [Current.all]
   combines a failure with a component still running. *)
type value = Image of { id : string; commit : string } | Base of Pipeline_state.freshness
type status = Running | Done of (value, string) result

let components : (string, status) Hashtbl.t = Hashtbl.create 8

let report name term =
  let open Current.Syntax in
  let+ st = Current.state ~hidden:true term in
  Hashtbl.replace components name
    (match st with Ok v -> Done (Ok v) | Error (`Msg m) -> Done (Error m) | Error (`Active _) -> Running)

let label = function None -> "local" | Some c -> c
let image_component connection = "image " ^ label connection
let base_component connection name = Printf.sprintf "bases %s %s" (label connection) name

(* A base's committed digest against what its tag resolves to now (B3),
   classified by [Pipeline_state.freshness]: logged, as a warning unless
   current, and reported in --once's summary. It never fails the pipeline,
   nor triggers a build. *)
let base_freshness ~repo ~src ?connection (name, tag) =
  let open Current.Syntax in
  let committed = Current.catch (at_commit ~repo ~src (Protocol_label.containerfile_base_at name)) in
  let resolved = Current.catch (Podman.resolve_image ~schedule:weekly ?connection tag) in
  report (base_component connection name)
    (let+ committed and+ resolved in
     let msg = function Ok v -> Ok v | Error (`Msg e) -> Error e in
     let f = Pipeline_state.freshness ~committed:(msg committed) ~resolved:(msg resolved) in
     let text = Pipeline_state.describe ~tag f in
     if Pipeline_state.is_current f then Logs.info (fun m -> m "bases: %s" text)
     else Logs.warn (fun m -> m "bases: %s" text);
     Base f)

let default_bases = [ ("OPAM_BASE", opam_base_tag); ("DEBIAN_BASE", debian_tag) ]

(* One machine: build, tag. The interface number
   and the opam-repository commit come from the commit built, not the
   working tree; unreadable, the step fails and nothing is built or tagged
   (B4). The image is labelled with what it was built from (B3): the
   commit, which Podman.build checks out (never a working tree, so the
   label is exact), and the opam-repository commit; the bases' digests are
   the Containerfile's own, which it labels itself. Reported once built
   and tagged. *)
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
  let image =
    Podman.build ?connection ~containerfile:"sandbox/Containerfile"
      ~ignorefile:"sandbox/containerignore" ~context:"agent" ~build_args src
  in
  let tagged = Podman.tag ?connection ~tag image in
  report (image_component connection)
    (let+ id = image and+ () = tagged and+ commit = src in
     Image { id; commit = Podman.Commit.hash commit })

let pipeline ~bases ~tag ~repo ~connections () =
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

(* The id [tag] names on [connection] now, as Podman says. *)
let tagged_id ?connection tag =
  let args =
    (match connection with Some c -> [ "--connection"; c ] | None -> [])
    @ [ "image"; "inspect"; "--format"; "{{.Id}}"; tag ]
  in
  let ic = Unix.open_process_args_in "podman" (Array.of_list ("podman" :: args)) in
  let out = In_channel.input_all ic in
  match Unix.close_process_in ic with Unix.WEXITED 0 -> Some (String.trim out) | _ -> None

let strip_sha256 id = if String.starts_with ~prefix:"sha256:" id then String.sub id 7 (String.length id - 7) else id

(* --once's summary, from what the components reported and what Podman
   says of each tag now (not the cache's word): one line each. Whether
   every image is built and its tag names it. *)
let summary ~bases ~tag ~connections =
  let line fmt = Printf.ksprintf (fun s -> print_endline ("pipeline: " ^ s)) fmt in
  let ok =
    List.fold_left
      (fun ok connection ->
        let ok =
          match Hashtbl.find_opt components (image_component connection) with
          | Some (Done (Ok (Base _))) ->
              line "FAILED (%s): the image's report is a base's" (label connection);
              false
          | Some (Done (Ok (Image { id; commit }))) -> (
              match tagged_id ?connection tag with
              | Some t when strip_sha256 t = strip_sha256 id ->
                  line "%s = %s from %s (%s)" tag (strip_sha256 id) commit (label connection);
                  ok
              | Some t ->
                  line "FAILED (%s): %s names %s, not the image built (%s)" (label connection) tag t (strip_sha256 id);
                  false
              | None ->
                  line "FAILED (%s): %s does not exist after tagging" (label connection) tag;
                  false)
          | Some (Done (Error e)) ->
              line "FAILED (%s): %s" (label connection) e;
              false
          | Some Running | None ->
              line "FAILED (%s): not finished" (label connection);
              false
        in
        List.iter
          (fun (name, base_tag) ->
            match Hashtbl.find_opt components (base_component connection name) with
            | Some (Done (Ok (Base f))) -> line "bases (%s): %s" (label connection) (Pipeline_state.describe ~tag:base_tag f)
            | Some (Done (Ok (Image _))) -> line "bases (%s): %s: the report is an image's" (label connection) name
            | Some (Done (Error e)) -> line "bases (%s): %s: %s" (label connection) name e
            | Some Running | None -> line "bases (%s): %s: not finished" (label connection) name)
          bases;
        ok)
      true connections
  in
  ok

let main config repo connections tag once bases =
  let bases = if bases = [] then default_bases else bases in
  match git_toplevel repo with
  | Error _ as e -> e
  | Ok repo -> (
      let repo = Fpath.v repo in
      let connections =
        match connections with
        | [] -> [ None ]
        | cs -> List.map (fun c -> if c = "local" then None else Some c) cs
      in
      let state = Fpath.to_string (Current.state_dir "pipeline") in
      match Pipeline_state.lock state with
      | Error e -> Error (`Msg e)
      | Ok _lock ->
          (* Before the engine restores anything (B1). *)
          Current_cache.Db.init ();
          let r =
            Pipeline_state.repair ~build_op:Podman.build_op ~tag_op:Podman.tag_op
              ?resolve_op:(if once then Some Podman.resolve_op else None)
              (Lazy.force Current.Db.v)
          in
          Logs.info (fun m ->
              m "restored state: %d failure(s) to retry, %d tag(s) to redo, %d resolution(s) to redo, %d image(s) gone to rebuild%s"
                r.failed r.tags r.resolutions (List.length r.gone)
                (if r.gone = [] then "" else " (" ^ String.concat ", " r.gone ^ ")"));
          List.iter
            (fun (id, e) -> Logs.warn (fun m -> m "restored state: could not check that image %s exists: %s" id e))
            r.unknown;
          let engine = Current.Engine.create ~config (pipeline ~bases ~tag ~repo ~connections) in
          if not once then Lwt_main.run (Current.Engine.thread engine)
          else
            (* Every component settled, each by its own report: the build and
               tag of each connection, and each base's check. *)
            let expected =
              List.concat_map
                (fun c -> image_component c :: List.map (fun (n, _) -> base_component c n) bases)
                connections
            in
            let settled () =
              List.for_all
                (fun n -> match Hashtbl.find_opt components n with Some (Done _) -> true | _ -> false)
                expected
            in
            let rec wait () = if settled () then Lwt.return_unit else Lwt.bind (Lwt_unix.sleep 0.5) wait in
            Lwt_main.run (Lwt.pick [ Current.Engine.thread engine; wait () ]);
            if summary ~bases ~tag ~connections then Ok () else exit 1)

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

let once =
  Arg.value
  @@ Arg.flag
  @@ Arg.info [ "once" ]
       ~doc:
         "Build once and exit, when every machine's build, tag and base check have settled: a summary line \
          each on stdout (the image the tag names, from which commit; each base current, moved or not \
          checked, as its tag resolves at this run: resolved afresh, never a restored answer), and exit \
          status 0 if every image is built and its tag names it, 1 otherwise. Without it, the pipeline \
          keeps watching for commits (and resolves the bases' tags weekly). A build has no time limit; an \
          index inspection, 60 s. Interrupted (Ctrl-C), it exits at once: a build cut off is not tagged, \
          and is redone by the next run."

let bases =
  Arg.value
  @@ Arg.opt_all (Arg.pair ~sep:'=' Arg.string Arg.string) []
  @@ Arg.info [ "base" ] ~docv:"NAME=TAG"
       ~doc:
         "A base to check: the Containerfile's $(b,ARG NAME) against what TAG resolves to. Repeatable; \
          default: OPAM_BASE=docker.io/ocaml/opam:debian-12-ocaml-5.3 and \
          DEBIAN_BASE=docker.io/library/debian:bookworm-slim. For tests."

let () =
  Prometheus_unix.Logging.init ();
  let cmd =
    Cmd.v
      (Cmd.info "pipeline" ~doc:"Build the agent image incrementally with Podman.")
      Term.(
        term_result
          (const main $ Current.Config.cmdliner $ repo $ connections $ tag $ once $ bases))
  in
  exit (Cmd.eval cmd)
