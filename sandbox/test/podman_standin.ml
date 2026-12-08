(* A stand-in for podman, for control's tests: no container, only their names
   and states, in the directory that $STANDIN names (Standin_state). It answers
   the commands control uses, in the forms control reads. What it prints, its
   errors and its exit statuses are copied from Podman 6.2.0 (2026-12-08). It
   is not Podman: what Podman does is api_check's to show.

   A command or an option that it does not know is an error, also kept for the
   test to see: a new use of podman in control shows. *)

open Standin_state

exception Error of int * string
exception Unknown of string

let error status fmt = Printf.ksprintf (fun e -> raise (Error (status, e))) fmt
let unknown fmt = Printf.ksprintf (fun e -> raise (Unknown e)) fmt

(* --- Reading the arguments ------------------------------------------------ *)

(* The options, then the rest, from the first argument that is none of them. *)
let rec options ~flags ~values = function
  | o :: rest when List.mem o flags ->
      let l, rest = options ~flags ~values rest in
      ((o, "") :: l, rest)
  | o :: v :: rest when List.mem o values ->
      let l, rest = options ~flags ~values rest in
      ((o, v) :: l, rest)
  | "--" :: rest -> ([], rest)
  | o :: rest when String.starts_with ~prefix:"--" o && String.contains o '=' ->
      let i = String.index o '=' in
      let k = String.sub o 0 i in
      if not (List.mem k values) then unknown "option %s" o;
      let l, rest = options ~flags ~values rest in
      ((k, String.sub o (i + 1) (String.length o - i - 1)) :: l, rest)
  | o :: _ when String.starts_with ~prefix:"-" o && o <> "-" -> unknown "option %s" o
  | rest -> ([], rest)

let all k l = List.filter_map (fun (k', v) -> if k = k' then Some v else None) l

let pair s =
  match String.index_opt s '=' with
  | Some i -> (String.sub s 0 i, String.sub s (i + 1) (String.length s - i - 1))
  | None -> (s, "")

(* --filter label=K, label=K=V, name=^NAME$ *)
let selected ~name ~labels filters =
  List.for_all
    (fun f ->
      match pair f with
      | "label", l when String.contains l '=' -> List.mem (pair l) labels
      | "label", k -> List.mem_assoc k labels
      | "name", n when String.length n > 2 && n.[0] = '^' && n.[String.length n - 1] = '$' ->
          String.sub n 1 (String.length n - 2) = name
      | _ -> unknown "filter %s" f)
    filters

(* --- The objects ---------------------------------------------------------- *)

let container t which =
  match List.find_opt (fun c -> c.name = which || c.id = which) t.containers with
  | Some c -> c
  | None -> error 125 "no container with name or ID %S found: no such container" which

let set t (c : container) = { t with containers = List.map (fun (x : container) -> if x.id = c.id then c else x) t.containers }
let image t which = List.find_opt (fun (i : image) -> i.image_id = which || List.mem which i.names) t.images
let network t which = List.find_opt (fun n -> n.network = which) t.networks

let id_of s = Digest.(to_hex (string s) ^ to_hex (string (s ^ "'")))
let strings l = `List (List.map (fun s -> `String s) l)
let assoc l = `Assoc (List.map (fun (k, v) -> (k, `String v)) l)

(* What the program in the container says once it is ready: agentd's line, or
   the egress proxy's. *)
let ready labels = (Unix.gettimeofday (), if List.mem_assoc "abscind.proxy-protocol" labels then "PROXY_READY" else "AGENTD_READY")

let run t args =
  let options, rest =
    options args
      ~flags:[ "--detach"; "--init"; "--read-only" ]
      ~values:
        [
          "--name"; "--label"; "--network"; "--user"; "--cap-drop"; "--cap-add"; "--security-opt"; "--memory";
          "--pids-limit"; "--log-driver"; "--log-opt"; "--cpus"; "--env"; "--publish"; "--entrypoint"; "--secret";
          "--volume";
        ]
  in
  let one k = match all k options with [ v ] -> v | _ -> unknown "run without one %s" k in
  let name = one "--name" and networks = all "--network" options in
  let wanted, command = match rest with i :: c -> (i, c) | [] -> unknown "run without an image" in
  (match List.find_opt (fun (c : container) -> c.name = name) t.containers with
  | Some c ->
      error 125
        "creating container storage: the container name %S is already in use by %s. You have to remove that container to \
         be able to reuse that name: that name is already in use, or use --replace to instruct Podman to do so."
        name c.id
  | None -> ());
  let i = match image t wanted with Some i -> i | None -> unknown "run of a missing image, which Podman would pull" in
  List.iter
    (fun n ->
      if network t n = None then
        error 125 "unable to find network with name or ID %s: network not found" n)
    networks;
  List.iter
    (fun s ->
      let s = List.hd (String.split_on_char ',' s) in
      if not (List.mem s t.secrets) then error 125 "no secret with name or id %S: no such secret" s)
    (all "--secret" options);
  (* A named volume that is missing is made. *)
  let volumes =
    List.filter_map
      (fun v ->
        match String.split_on_char ':' v with
        | v :: _ when v <> "" && v.[0] <> '/' && not (List.exists (fun x -> x.volume = v) t.volumes) ->
            Some { volume = v; volume_labels = [] }
        | _ -> None)
      (all "--volume" options)
  in
  let given = List.map pair (all "--label" options) in
  let labels = List.filter (fun (k, _) -> not (List.mem_assoc k given)) i.image_labels @ given in
  let id = id_of (Printf.sprintf "%s %d" name t.serial) in
  let port =
    match all "--publish" options with
    | [] -> None
    | [ "127.0.0.1::8787" ] -> Some (40000 + (t.serial mod 1000))
    | p -> unknown "--publish %s" (String.concat " " p)
  in
  let c =
    {
      id; name; image = wanted; image_id = i.image_id; options; command; labels;
      created = truncate (Unix.time ()); port; state = "running"; networks; log = [ ready labels ];
    }
  in
  ({ t with containers = c :: t.containers; volumes = volumes @ t.volumes }, id ^ "\n")

let ps_json c =
  `Assoc
    [
      ("Command", strings c.command);
      ("Created", `Int c.created);
      ("ExitCode", `Int (if c.state = "exited" then 143 else 0));
      ("Id", `String c.id);
      ("Image", `String c.image);
      ("ImageID", `String c.image_id);
      ("Labels", assoc c.labels);
      ("Names", strings [ c.name ]);
      ("Networks", strings c.networks);
      ( "Ports",
        match c.port with
        | None -> `Null
        | Some p ->
            `List
              [
                `Assoc
                  [
                    ("host_ip", `String "127.0.0.1"); ("container_port", `Int 8787); ("host_port", `Int p);
                    ("range", `Int 1); ("protocol", `String "tcp");
                  ];
              ] );
      ("State", `String c.state);
      ( "Status",
        `String
          (match c.state with
          | "running" -> "Up 1 second"
          | "paused" -> "Paused"
          | "created" -> "Created"
          | _ -> "Exited (143) 1 second ago") );
    ]

let json j = Yojson.Safe.pretty_to_string j ^ "\n"
let per_line l = String.concat "" (List.map (fun s -> s ^ "\n") l)

(* A command's new state and what it prints; or one that never ends. *)
let answer ~dir t args =
  let same out = (t, out) in
  let exists b = if b then same "" else error 1 "" in
  match args with
  | "run" :: rest -> run t rest
  | "ps" :: rest -> (
      match options rest ~flags:[ "--all"; "--no-trunc" ] ~values:[ "--filter"; "--format" ] with
      | o, [] when List.mem_assoc "--all" o -> (
          let l = List.filter (fun c -> selected ~name:c.name ~labels:c.labels (all "--filter" o)) t.containers in
          match all "--format" o with
          | [ "json" ] -> same (json (`List (List.map ps_json l)))
          | [ "{{.ID}}" ] when List.mem_assoc "--no-trunc" o -> same (per_line (List.map (fun c -> c.id) l))
          | _ -> unknown "ps's format")
      | _ -> unknown "ps's arguments")
  | [ "inspect"; "--format"; format; which ] -> (
      match List.find_opt (fun c -> c.name = which || c.id = which) t.containers with
      | None -> error 125 "no such object: %S" which
      | Some c -> (
          let running = string_of_bool (c.state = "running") in
          let driver = match all "--log-driver" c.options with d :: _ -> d | [] -> "journald" in
          match format with
          | "{{.State.Running}}" -> same (running ^ "\n")
          | "{{.HostConfig.LogConfig.Type}}" -> same (driver ^ "\n")
          | "{{range $n, $v := .NetworkSettings.Networks}}{{println $n}}{{end}}" ->
              same (per_line (List.sort compare c.networks) ^ "\n")
          | "{{.State.Running}} {{.Image}} {{.HostConfig.LogConfig.Type}}" ->
              same (Printf.sprintf "%s %s %s\n" running c.image_id driver)
          | f -> unknown "inspect's format %s" f))
  | "rm" :: rest -> (
      match options rest ~flags:[ "--force" ] ~values:[ "--time" ] with
      | o, [ which ] when List.mem_assoc "--force" o -> (
          match container t which with
          | c -> ({ t with containers = List.filter (fun (x : container) -> x.id <> c.id) t.containers }, which ^ "\n")
          | exception Error _ -> same "")
      | _ -> unknown "rm's arguments")
  | [ "stop"; "--time"; _; which ] -> (
      let c = container t which in
      match c.state with
      | "created" -> same (which ^ "\n")
      | "running" | "exited" -> (set t { c with state = "exited" }, which ^ "\n")
      | _ -> error 125 "container %s is running or paused, refusing to clean up: container state improper" c.id)
  | [ "start"; which ] -> (
      let c = container t which in
      match c.state with
      | "exited" | "created" -> (set t { c with state = "running"; log = c.log @ [ ready c.labels ] }, which ^ "\n")
      | "running" -> same (which ^ "\n")
      | s -> unknown "start of a container that is %s" s)
  | [ "pause"; which ] ->
      let c = container t which in
      if c.state = "paused" then error 125 "%S is already paused: container state improper" c.id;
      if c.state <> "running" then error 125 "%S is not running, can't pause: container state improper" c.state;
      (set t { c with state = "paused" }, which ^ "\n")
  | [ "unpause"; which ] ->
      let c = container t which in
      if c.state <> "paused" then error 125 "%S is not paused, can't unpause: container state improper" c.id;
      (set t { c with state = "running" }, which ^ "\n")
  | "logs" :: rest -> (
      match options rest ~flags:[] ~values:[ "--since"; "--tail" ] with
      | o, [ which ] ->
          let since =
            match all "--since" o with
            | [] -> 0.
            | [ s ] -> ( match float_of_string_opt s with Some f -> f | None -> unknown "logs --since %s" s)
            | _ -> unknown "logs's arguments"
          in
          same (per_line (List.filter_map (fun (at, l) -> if at >= since then Some l else None) (container t which).log))
      | _ -> unknown "logs's arguments")
  | [ "image"; "exists"; which ] -> exists (image t which <> None)
  | [ "image"; "inspect"; "--format"; format; which ] -> (
      match (image t which, format) with
      | None, _ -> error 125 "%s: image not known" which
      | Some i, "{{.Id}}" -> same (i.image_id ^ "\n")
      | Some i, f -> (
          match Scanf.sscanf_opt f "{{index .Config.Labels %S}}%!" Fun.id with
          | Some l -> same (Option.value (List.assoc_opt l i.image_labels) ~default:"" ^ "\n")
          | None -> unknown "image inspect's format %s" f))
  | [ "images"; "--format"; "json" ] ->
      (* Once for each of its names, with all of them each time. *)
      let one (i : image) _ =
        `Assoc
          [
            ("Id", `String i.image_id); ("Names", strings i.names); ("Labels", assoc i.image_labels);
            ("Digest", `String ("sha256:" ^ id_of i.image_id)); ("Created", `Int 1796762370);
          ]
      in
      same (json (`List (List.concat_map (fun (i : image) -> List.map (one i) i.names) t.images)))
  | [ "network"; "exists"; n ] -> exists (network t n <> None)
  | "network" :: "create" :: rest -> (
      match options rest ~flags:[ "--internal" ] ~values:[ "--label" ] with
      | o, [ n ] ->
          if network t n <> None then error 125 "netavark: network already exists %s" n;
          ( { t with networks = { network = n; network_labels = List.map pair (all "--label" o); dns = [] } :: t.networks },
            n ^ "\n" )
      | _ -> unknown "network create's arguments")
  | [ "network"; "connect"; "--alias"; _; n; which ] ->
      let c = container t which in
      if network t n = None then error 125 "unable to find network with name or ID %s: network not found" n;
      if List.mem n c.networks then
        error 125 "container %s is already connected to network %s: network is already connected" c.id n;
      (set t { c with networks = n :: c.networks }, "")
  | [ "network"; "disconnect"; "--force"; n; which ] ->
      let c = container t which in
      if not (List.mem n c.networks) then error 125 "container %s is not connected to network %s" c.name n;
      (set t { c with networks = List.filter (( <> ) n) c.networks }, "")
  | [ "network"; "rm"; n ] ->
      if network t n = None then error 1 "unable to find network with name or ID %s: network not found" n;
      if List.exists (fun (c : container) -> List.mem n c.networks) t.containers then
        error 2 "%S has associated containers with it. Use -f to forcibly delete containers and pods: network is being used" n;
      ({ t with networks = List.filter (fun x -> x.network <> n) t.networks }, n ^ "\n")
  | "network" :: "ls" :: rest -> (
      match options rest ~flags:[] ~values:[ "--filter"; "--format" ] with
      | o, [] when all "--format" o = [ "{{.Name}}" ] ->
          same
            (per_line
               (List.filter_map
                  (fun n -> if selected ~name:n.network ~labels:n.network_labels (all "--filter" o) then Some n.network else None)
                  t.networks))
      | _ -> unknown "network ls's arguments")
  | [ "network"; "inspect"; which ] -> (
      match network t which with
      | None -> error 125 "network %s: unable to find network with name or ID %s: network not found" which which
      | Some n ->
          same
            (json
               (`List
                 [
                   `Assoc
                     ([ ("name", `String n.network); ("labels", assoc n.network_labels) ]
                     @ if n.dns = [] then [] else [ ("network_dns_servers", strings n.dns) ]);
                 ])))
  | "network" :: "update" :: rest -> (
      match options rest ~flags:[] ~values:[ "--dns-add"; "--dns-drop" ] with
      | o, [ which ] when network t which <> None ->
          let change n =
            if n.network <> which then n
            else { n with dns = List.filter (fun d -> not (List.mem d (all "--dns-drop" o))) n.dns @ all "--dns-add" o }
          in
          ({ t with networks = List.map change t.networks }, "")
      | _ -> unknown "network update's arguments")
  | [ "secret"; "create"; s; "-" ] ->
      if List.mem s t.secrets then error 125 "%s: secret name in use" s;
      ({ t with secrets = s :: t.secrets }, String.sub (id_of s) 0 25 ^ "\n")
  | [ "secret"; "ls"; "--format"; "{{.Name}}" ] -> same (per_line t.secrets)
  | [ "secret"; "rm"; s ] ->
      if not (List.mem s t.secrets) then error 125 "no secret with name or id %S: no such secret" s;
      ({ t with secrets = List.filter (( <> ) s) t.secrets }, String.sub (id_of s) 0 25 ^ "\n")
  | [ "volume"; "exists"; v ] -> exists (List.exists (fun x -> x.volume = v) t.volumes)
  | "volume" :: "create" :: rest -> (
      match options rest ~flags:[] ~values:[ "--label" ] with
      | o, [ v ] ->
          if List.exists (fun x -> x.volume = v) t.volumes then
            error 125 "volume with name %s already exists: volume already exists" v;
          ({ t with volumes = { volume = v; volume_labels = List.map pair (all "--label" o) } :: t.volumes }, v ^ "\n")
      | _ -> unknown "volume create's arguments")
  | "volume" :: "ls" :: rest -> (
      match options rest ~flags:[] ~values:[ "--filter"; "--format" ] with
      | o, [] -> (
          let l = List.filter (fun v -> selected ~name:v.volume ~labels:v.volume_labels (all "--filter" o)) t.volumes in
          match all "--format" o with
          | [ "{{.Name}}" ] -> same (per_line (List.map (fun v -> v.volume) l))
          | [ "json" ] ->
              same
                (json (`List (List.map (fun v -> `Assoc [ ("Name", `String v.volume); ("Labels", assoc v.volume_labels) ]) l)))
          | _ -> unknown "volume ls's format")
      | _ -> unknown "volume ls's arguments")
  | [ "volume"; "rm"; v ] -> (
      if not (List.exists (fun x -> x.volume = v) t.volumes) then error 1 "no volume with name %S found: no such volume" v;
      let uses (c : container) =
        List.exists (fun x -> List.hd (String.split_on_char ':' x) = v) (all "--volume" c.options)
      in
      match List.find_opt uses t.containers with
      | Some c -> error 2 "volume %s is being used by the following container(s): %s: volume is being used" v c.id
      | None -> ({ t with volumes = List.filter (fun x -> x.volume <> v) t.volumes }, v ^ "\n"))
  (* Under the test's directory: control reads a file there. *)
  | [ "info"; "--format"; "{{.Host.Security.Rootless}} {{.Store.RunRoot}}" ] ->
      same (Printf.sprintf "true %s\n" (Filename.concat dir "runroot"))
  (* There is no agentd, nor any other program, to run. *)
  | "exec" :: _ -> error 125 "the stand-in runs no program in a container"
  | [ "standin"; "hello" ] -> same "abscind's stand-in for podman\n"
  (* For sandbox/scripts/standin_check.sh: an image, and the next [run] to fail
     with its work half done. *)
  | "standin" :: "image" :: image_id :: labels :: names -> (
      match Yojson.Safe.from_string labels with
      | `Assoc l ->
          let image_labels = List.filter_map (function k, `String v -> Some (k, v) | _ -> None) l in
          ({ t with images = { image_id; names; image_labels } :: t.images }, "")
      | _ -> unknown "labels that are no object")
  | [ "standin"; "half"; words ] ->
      ({ t with rules = [ { which = Words words; how = Work_then_fail "half done"; deaf = false } ] }, "")
  | _ -> unknown "podman %s" (String.concat " " args)

let contains s sub =
  let n = String.length sub in
  let rec at i = i + n <= String.length s && (String.sub s i n = sub || at (i + 1)) in
  at 0

(* Until it is killed, or the test is gone: nothing else would end it then. *)
let rec for_ever parent =
  Unix.sleep 1;
  if Unix.getppid () = parent then for_ever parent else exit 1

let podman dir args =
  let parent = Unix.getppid () in
  (* Control gives a stdin to these alone. *)
  let stdin =
    match args with [ "secret"; "create"; _; "-" ] | "exec" :: "-i" :: _ -> In_channel.input_all In_channel.stdin | _ -> ""
  in
  (* These go on until they are killed. *)
  let endless = match args with "events" :: _ | "logs" :: "--follow" :: _ -> true | _ -> false in
  let outcome, rule =
    update dir @@ fun t ->
    let t = { t with commands = { args; stdin } :: t.commands; serial = t.serial + 1 } in
    let applies r =
      match r.which with
      | Nth n -> n = List.length t.commands
      | From n -> n <= List.length t.commands
      | Words w -> contains (String.concat " " args) w
    in
    let rule =
      if endless then Some { which = Words ""; how = Hang; deaf = false } else List.find_opt applies t.rules
    in
    match rule with
    | Some { how = Fail e; _ } -> (t, (Result.Error (125, e), None))
    | Some { how = Hang; _ } -> (t, (Ok "", rule))
    (* Waited for below, where the state is free for others. *)
    | Some { how = Slow _; _ } -> (t, (Ok "", rule))
    | Some { how = Work_then_fail e; _ } -> (
        match (answer ~dir t args, args) with
        | ({ containers = c :: rest; _ } as t, _), "run" :: _ ->
            ({ t with containers = { c with state = "created"; log = [] } :: rest }, (Result.Error (126, e), None))
        | (t, _), _ -> (t, (Result.Error (125, e), None))
        (* The no of an [exists] is an answer, not a failure. *)
        | exception Error (1, "") -> (t, (Result.Error (125, e), None))
        | exception Error (status, e) -> (t, (Result.Error (status, e), None))
        | exception Unknown e -> ({ t with unknown = e :: t.unknown }, (Result.Error (125, "the stand-in does not know: " ^ e), None)))
    | Some { how = Work_then_hang | Warn _; _ } | None -> (
        let rule = match rule with Some { how = Warn w; _ } -> prerr_endline w; None | _ -> rule in
        match answer ~dir t args with
        | t, out -> (t, (Ok out, rule))
        | exception Error (status, e) -> (t, (Result.Error (status, e), rule))
        | exception Unknown e -> ({ t with unknown = e :: t.unknown }, (Result.Error (125, "the stand-in does not know: " ^ e), None)))
  in
  let outcome, rule =
    match rule with
    | Some { how = Slow seconds; _ } ->
        Unix.sleepf seconds;
        ( (update dir @@ fun t ->
           match answer ~dir t args with
           | t, out -> (t, Ok out)
           | exception Error (status, e) -> (t, Result.Error (status, e))
           | exception Unknown e -> ({ t with unknown = e :: t.unknown }, Result.Error (125, "the stand-in does not know: " ^ e))),
          None )
    | _ -> (outcome, rule)
  in
  (match outcome with Ok out -> print_string out | Error (_, "") -> () | Error (_, e) -> prerr_endline ("Error: " ^ e));
  flush_all ();
  (match rule with
  | Some { deaf; _ } ->
      if deaf then Sys.set_signal Sys.sigterm Sys.Signal_ignore;
      for_ever parent
  | None -> ());
  match outcome with Ok _ -> exit 0 | Error (status, _) -> exit status

let () =
  let dir = Sys.getenv "STANDIN" in
  match Array.to_list Sys.argv with
  (* This machine's addresses, which control asks [ip] for. *)
  | [ "ip"; "-j"; "address" ] -> print_string {|[{"ifname":"lo","addr_info":[{"family":"inet","local":"127.0.0.1"}]},{"ifname":"eth0","addr_info":[{"family":"inet","local":"192.0.2.7"}]}]|}
  | _ :: args -> podman dir args
  | [] -> exit 2
