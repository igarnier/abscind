(* The image pipeline: builds the agent image and the egress proxy's
   (sandbox/Containerfile, its last stage and its target proxy) from the
   head commit of this repository, on each Podman connection given, and tags
   them localhost/abscind-agent:latest and localhost/abscind-proxy:latest
   there.

   Inputs, and what makes the images rebuild: the repository's head commit
   only (watched: a new commit rebuilds). The base images are committed by
   digest in sandbox/Containerfile, and the OCaml dependencies
   (opam-repository commit, package versions) in agent/deps/: bumping
   either is a commit (B3). Nothing else: an unchanged commit is never
   rebuilt. Apart from the build, the bases' tags are resolved weekly, to
   say when one has moved past its committed digest (never to rebuild).

   The proxy's image is built at each commit too, but nothing of the commit
   is in it: while its own sources are the same, Podman's cache gives the
   same id, and control leaves its proxy running (yp755r7g).

   --once runs until every component has settled and prints a summary;
   without it the pipeline keeps watching. Either way, at start, what
   OCurrent would restore as settled is checked first (Pipeline_state:
   failures retried, tags redone, builds whose image is gone rebuilt),
   and one pipeline at a time holds var/ (B1). *)

module Podman = Current_podman

let weekly = Current_cache.Schedule.v ~valid_for:(Duration.of_day 7) ()

let opam_base_tag = "docker.io/ocaml/opam:debian-12-ocaml-5.3"
let debian_tag = "docker.io/library/debian:bookworm-slim"
(* The images, and their default tag: the one control runs, so building it
   is a deployment (new sandboxes start from the agent image, and Ilias's
   live control restarts its proxy on a new proxy image). --tag builds both
   under another, to check them before they become :latest: one option for
   all of them, so that checking one never deploys the other. *)
type image = Agent | Proxy

let images = [ Agent; Proxy ]
let repository = function Agent -> "localhost/abscind-agent" | Proxy -> "localhost/abscind-proxy"
let name_of ~tag image = repository image ^ ":" ^ tag
let default_tag = "latest"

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
type value = Built of { id : string; commit : string } | Base of Pipeline_state.freshness
type status = Running | Done of (value, string) result

let components : (string, status) Hashtbl.t = Hashtbl.create 8

let report name term =
  let open Current.Syntax in
  let+ st = Current.state ~hidden:true term in
  Hashtbl.replace components name
    (match st with Ok v -> Done (Ok v) | Error (`Msg m) -> Done (Error m) | Error (`Active _) -> Running)

let label = function None -> "local" | Some c -> c
let image_component connection image = Printf.sprintf "image %s %s" (label connection) (repository image)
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

(* One image on one machine: its build. Its interface number and the
   opam-repository commit come from the commit built, not the working tree;
   unreadable, the step fails and nothing is built or tagged (B4). The agent
   image is labelled with what it was built from (B3): the commit, which
   Podman.build checks out (never a working tree, so the label is exact),
   and the opam-repository commit; the bases' digests are the
   Containerfile's own, which it labels itself. The proxy's has no commit
   label, so that its id stays while its sources do. *)
let build_on ~repo ~src connection image =
  let open Current.Syntax in
  let opam_repository = at_commit ~repo ~src Protocol_label.opam_repository_at in
  let target, build_args, labels =
    match image with
    | Agent ->
        ( None,
          (let+ protocol = at_commit ~repo ~src Protocol_label.at in
           [ ("ABSCIND_PROTOCOL", protocol) ]),
          let+ opam_repository and+ commit = src in
          [ ("abscind.commit", Podman.Commit.hash commit); ("abscind.opam-repository", opam_repository) ] )
    | Proxy ->
        ( Some "proxy",
          Current.return [],
          let+ protocol = at_commit ~repo ~src Protocol_label.proxy_at and+ opam_repository in
          [ ("abscind.proxy-protocol", protocol); ("abscind.opam-repository", opam_repository) ] )
  in
  Podman.build ?connection ?target ~containerfile:"sandbox/Containerfile"
    ~ignorefile:"sandbox/containerignore" ~context:"agent" ~build_args ~labels src

(* One machine: every image built, then every one tagged; none if a build
   fails. Tagging is a deployment, and one image of a commit without the
   others can be one control refuses: no sandbox could be created until the
   build is repaired. Each is reported once tagged. *)
let images_on ~tag ~repo ~src connection =
  let open Current.Syntax in
  let built = List.map (fun image -> (image, build_on ~repo ~src connection image)) images in
  let all = Current.catch ~hidden:true (Current.all (List.map (fun (_, b) -> Current.ignore_value b) built)) in
  List.map
    (fun (image, built) ->
      let checked =
        (* Its own failure first. *)
        let* id = built in
        let* all in
        match all with
        | Ok () -> Current.return id
        | Error _ -> Current.fail "built, but not tagged: another image's build failed"
      in
      let tagged = Podman.tag ?connection ~tag:(name_of ~tag image) checked in
      report (image_component connection image)
        (let+ id = checked and+ () = tagged and+ commit = src in
         Built { id; commit = Podman.Commit.hash commit }))
    built

let pipeline ~bases ~tag ~repo ~connections () =
  let src = Podman.head_commit repo in
  Current.all
    (List.concat_map (images_on ~tag ~repo ~src) connections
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
        let image_ok image =
          let name = name_of ~tag image in
          let failed fmt = Printf.ksprintf (fun s -> line "FAILED (%s): %s: %s" (label connection) name s; false) fmt in
          match Hashtbl.find_opt components (image_component connection image) with
          | Some (Done (Ok (Base _))) -> failed "the image's report is a base's"
          | Some (Done (Ok (Built { id; commit }))) -> (
              match tagged_id ?connection name with
              | Some t when strip_sha256 t = strip_sha256 id ->
                  line "%s = %s from %s (%s)" name (strip_sha256 id) commit (label connection);
                  true
              | Some t -> failed "names %s, not the image built (%s)" t (strip_sha256 id)
              | None -> failed "does not exist after tagging")
          | Some (Done (Error e)) -> failed "%s" e
          | Some Running | None -> failed "not finished"
        in
        (* Every image's line, whatever the others did. *)
        let ok = List.fold_left (fun ok image -> image_ok image && ok) ok images in
        List.iter
          (fun (name, base_tag) ->
            match Hashtbl.find_opt components (base_component connection name) with
            | Some (Done (Ok (Base f))) -> line "bases (%s): %s" (label connection) (Pipeline_state.describe ~tag:base_tag f)
            | Some (Done (Ok (Built _))) -> line "bases (%s): %s: the report is an image's" (label connection) name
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
                (fun c -> List.map (image_component c) images @ List.map (fun (n, _) -> base_component c n) bases)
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

(* A tag alone: an image's name, which this option once took, would be read
   as a tag for the others too. *)
let tag_conv =
  let ok = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' | '-' -> true | _ -> false in
  let parse s =
    if s <> "" && String.length s <= 128 && s.[0] <> '.' && s.[0] <> '-' && String.for_all ok s then Ok s
    else Error (`Msg (Printf.sprintf "%S is not a tag (such as check; not an image's name)" s))
  in
  Arg.conv ~docv:"TAG" (parse, Format.pp_print_string)

let tag =
  Arg.value
  @@ Arg.opt tag_conv default_tag
  @@ Arg.info [ "tag" ] ~docv:"TAG"
       ~doc:
         "The tag to give the images, $(b,localhost/abscind-agent:TAG) and \
          $(b,localhost/abscind-proxy:TAG) (default: $(b,latest), what control \
          runs: tagging it is a deployment). Another tag builds images to check \
          before they become the default."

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
      (Cmd.info "pipeline" ~doc:"Build the agent image and the egress proxy's incrementally with Podman.")
      Term.(
        term_result
          (const main $ Current.Config.cmdliner $ repo $ connections $ tag $ once $ bases))
  in
  exit (Cmd.eval cmd)
