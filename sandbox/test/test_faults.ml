(* Each podman command of each operation going wrong, on the stand-in
   (harness.ml): what the client is told, what is left, and that the same
   request then succeeds.

   An operation is done once, well, to learn its commands. Then, for each of
   them, on a control and a stand-in of its own: the operation with that command
   failing, hanging, or doing its work and then failing or hanging; and the same
   again with every command after it failing too, control's cleanup included.
   Afterwards Podman is well, and the operation is asked for again. *)

open Harness

let contains = Helpers.contains

(* On control's clock, which runs ten times as fast: 2 s, long enough for the
   other commands on a loaded machine. *)
let podman_deadline = 20.
let speed = 10.

(* --- The operations ------------------------------------------------------- *)

let spec = Yojson.Safe.from_string {|{"agent": "claude", "secrets": {"S": {"value": "v"}}}|}
let path name rest = "/v1/sandboxes/" ^ name ^ rest
let well what (a : answer) = if a.status >= 300 then Alcotest.failf "%s, all well: %d %s" what a.status a.body
let create t key = put t key spec
let suspend mode t name = request t ~headers:json_headers "POST" (path name ("/suspend?mode=" ^ mode))
let resume t name = request t ~headers:json_headers "POST" (path name "/resume")
let delete rest t name = request t "DELETE" (path name rest)

(* [Create_beside]: another sandbox is there, and the proxy has died. *)
type operation = Create | Create_kept | Create_beside | Delete | Suspend of string | Resume of string

let title = function
  | Create -> "create"
  | Create_kept -> "create on kept volumes"
  | Create_beside -> "create, the proxy gone"
  | Delete -> "delete"
  | Suspend m -> "suspend, " ^ m
  | Resume m -> "resume from " ^ m

let prepare op t key name =
  let made () = well "create" (create t key) in
  match op with
  | Create -> ()
  | Create_kept ->
      made ();
      well "delete" (delete "?keepVolume=1" t name)
  | Create_beside ->
      well "another" (create t (key ^ "-another"));
      let proxy = Policy.proxy_name t.ctx in
      change t (fun s ->
          { s with containers = List.filter (fun (c : Standin_state.container) -> c.name <> proxy) s.containers })
  | Delete | Suspend _ -> made ()
  | Resume m ->
      made ();
      well "suspend" (suspend m t name)

let act op t key name =
  match op with
  | Create | Create_kept | Create_beside -> create t key
  | Delete -> delete "" t name
  | Suspend m -> suspend m t name
  | Resume _ -> resume t name

(* --- What is there -------------------------------------------------------- *)

type left = {
  container : Standin_state.container option;
  volumes : int;
  secrets : int;
  network : bool;
  directory : bool;
  record : string option;  (** Its state in the API; [None]: a 404. *)
  suspended : string option;
}

let look t name =
  let s = state t in
  let a = request t "GET" (path name "") in
  let record = if a.status = 200 then Some (Yojson.Safe.from_string a.body) else None in
  {
    container = List.find_opt (fun (c : Standin_state.container) -> c.name = name) s.containers;
    volumes = List.length (List.filter (fun (v : Standin_state.volume) -> contains v.volume name) s.volumes);
    secrets = List.length (List.filter (fun x -> contains x name) s.secrets);
    network = List.exists (fun (n : Standin_state.network) -> n.network = name ^ "-net") s.networks;
    directory = Sys.file_exists (Filename.concat t.ctx.state_dir name);
    record = Option.bind record (Helpers.string_member "state");
    suspended = Option.bind record (Helpers.string_member "suspended");
  }

let nothing l = l.container = None && l.volumes = 0 && l.secrets = 0 && (not l.network) && not l.directory
let container_state l = Option.map (fun (c : Standin_state.container) -> c.state) l.container

(* The file of a start that did not finish is there. *)
let unfinished t name = Sandbox.read_starting t.ctx (Option.get (Spec.Name.of_string name)) <> None

(* The file of a suspension is. *)
let marked t name = Sys.file_exists (Sandbox.suspended_file t.ctx (Option.get (Spec.Name.of_string name)))

(* All that a sandbox needs to work: what is wrong with it. [others]: and the
   other sandboxes' networks, for the proxy. *)
let incomplete ?(others = true) t name l =
  let proxy = List.find_opt (fun (c : Standin_state.container) -> c.name = Policy.proxy_name t.ctx) (state t).containers in
  let entry () =
    match
      Egress_policy.read_policy
        (Yojson.Safe.from_string (In_channel.with_open_bin (Policy.egress_dir t.ctx ^ "/policy.json") In_channel.input_all))
    with
    | Ok { policy; _ } -> List.exists (fun (s : Egress_policy.sandbox) -> s.name = name) policy.sandboxes
    | Error _ | (exception Sys_error _) -> false
  in
  (* The other sandboxes' too: a proxy that was started again. *)
  let attached (n : Standin_state.network) =
    (not (List.mem_assoc "abscind.egress-of" n.network_labels))
    || ((not others) && n.network <> name ^ "-net")
    || match proxy with Some p -> List.mem n.network p.networks | None -> false
  in
  List.filter_map
    (fun (what, ok) -> if ok then None else Some what)
    [
      ("its record does not say running", l.record = Some "running" && l.suspended = None);
      ("its container does not run", container_state l = Some "running");
      ("volumes", l.volumes = 2);
      (* agentd's token, the spec's and the proxy's address, twice. *)
      ("secrets", l.secrets = 4);
      ("its network", l.network);
      ("the proxy does not run", match proxy with Some p -> p.state = "running" | None -> false);
      ("the proxy is not on every sandbox's network", List.for_all attached (state t).networks);
      ("the policy is without it", entry ());
      ("the file of its start", not (unfinished t name));
      (* Not shown while it runs, but a crash would read as a suspension. *)
      ("the file of a suspension", not (marked t name));
    ]

(* --- What is expected ----------------------------------------------------- *)

(* The commands that may fail without harm, each with its reason: the operation
   goes on, and succeeds. By their first words, with NAME, PROXY and ANOTHER for
   the sandbox's, the proxy's and another sandbox's names. *)
let harmless op =
  match op with
  | Create | Create_kept | Create_beside ->
      [
        ("network disconnect", "an earlier network of the name, usually none; if it stays, network create fails");
        ("network rm", "the same");
        ("secret ls", "earlier secrets of the name, usually none; if they stay, secret create fails");
        ("volume exists", "taken for a no; if it is there, volume create fails (but for the record's volumesReused: zrsqh4hn)");
        ("inspect --format {{.State.Running}} {{.Image}}", "taken for a proxy that does not run, which is started again");
        ("rm --force --time 2 PROXY", "an earlier proxy; if it stays, its name is in use, and run fails");
        ("network exists", "taken for a no; if it is there, network create fails");
        ("info", "for the proxy's DNS server, which is then not set: logged, and the minute loop looks whether names resolve");
        ("network inspect", "the same");
        ("network update", "the same");
        ("logs", "asked again every 0.2 s, for 30 s");
        ("network connect --alias egress-proxy ANOTHER-net", "that other sandbox is attached at the next pass of the minute loop, which this test then does: h8n7pxv7");
      ]
  | Delete ->
      [
        ("network disconnect", "a network holds no work, and is found by its name at the next creation or deletion");
        ("network rm", "the same");
        ("secret ls", "secrets, the same: but until then they stay in Podman");
        ("secret rm", "the same");
      ]
  | Resume _ -> [ ("logs", "asked again every 0.2 s, for 30 s") ]
  | Suspend _ -> []

let passed_over op words = List.exists (fun (prefix, _) -> String.starts_with ~prefix words) (harmless op)

(* Where one of them does end the operation: it is there, so that making it
   after the wrong no fails. *)
let ends_it op words =
  match op with
  | Create_kept -> String.starts_with ~prefix:"volume exists" words
  | Create_beside -> String.starts_with ~prefix:"network exists" words
  | Create | Delete | Suspend _ | Resume _ -> false

type way = { how : Standin_state.how; broken_after : bool }

let fails w = match w.how with Fail _ | Work_then_fail _ -> true | Hang | Work_then_hang | Slow _ -> false
let works w = match w.how with Work_then_hang | Work_then_fail _ -> true | Fail _ | Hang | Slow _ -> false

(* h8n7pxv7: that network stays unattached until the minute loop's next pass. *)
let others w words =
  match w.how with
  | Fail _ -> w.broken_after || not (String.starts_with ~prefix:"network connect --alias egress-proxy ANOTHER-net" words)
  | _ -> true

let way_text w =
  (match w.how with
  | Fail _ -> "fails"
  | Hang -> "hangs"
  | Work_then_hang -> "works, then hangs"
  | Slow _ -> "is slow"
  | Work_then_fail _ -> "works, then fails")
  ^ if w.broken_after then ", and all after it fail" else ""

(* The list is true, both ways, for a command that fails and does nothing, all
   the others well: a success is of a listed one, and a listed one's is a
   success. *)
let as_listed op w ~words (a : answer) =
  match w with
  | { how = Fail _; broken_after = false } ->
      let success = a.status < 300 and listed = passed_over op words in
      if success && not listed then [ "a success, and its command is not in the list of the harmless" ]
      else if listed && (not success) && not (ends_it op words) then
        [ Printf.sprintf "%d, and its command is in the list of the harmless" a.status ]
      else []
  | _ -> []

(* What is wrong with an operation's answer [a] and what it left, [l]. *)
let wrong op w ~words ~last t name (a : answer) (l : left) ~(before : left) =
  let no what ok = if ok then [] else [ what ] in
  let status l = no (Printf.sprintf "%d %s" a.status (String.trim a.body)) (List.mem a.status l) in
  let volume_rm = List.exists (fun (c : Standin_state.command) -> match c.args with "volume" :: "rm" :: _ -> true | _ -> false) (commands t) in
  (* A hang is a 504 that names the command, whatever comes after it. *)
  (if fails w then no "a 504 without a hang" (a.status <> 504)
   else
     status [ 504 ]
     @ no "the 504 does not name the command"
         (let word = List.hd (String.split_on_char ' ' words) in
          contains a.body ("podman " ^ word) && contains a.body "podman_timeout"))
  @
  match op with
  | Create | Create_kept | Create_beside ->
      let made = a.status = 201 in
      no "a volume was removed" (not volume_rm)
      @ no "fewer volumes than before" (l.volumes >= before.volumes)
      (* [last]: only the record could not be read; the sandbox is made. *)
      @ (if made || last then incomplete ~others:(others w words) t name l
         else if w.broken_after then
           (* What its cleanup could not remove: never a sandbox that seems to
              run, nor one that another PUT would take for good. *)
           no "its record" (List.mem l.record [ None; Some "exited" ])
           @ no "half made, and not marked" (l.container = None || l.record = Some "exited")
         else no "it left more than volumes" (nothing { l with volumes = 0 }))
      @
      if not (fails w) then []
      else if made then no "made all the same" (passed_over op words && not w.broken_after)
      (* zrsqh4hn: a 400 when podman image exists fails. *)
      else status (if String.starts_with ~prefix:"image exists" words then [ 400; 500 ] else [ 500 ])
  | Delete -> (
      no "volumes removed before the container" ((not volume_rm) || l.container = None)
      @ no "the order: a volume is gone, and its directory is not" (l.volumes = 2 || not l.directory)
      @
      match a.status with
      | 204 -> no "something that holds work is left" (l.container = None && l.volumes = 0 && not l.directory)
      | 500 -> no "a 500 that touched the volumes" (l.volumes = 2 && not volume_rm)
      | 503 -> no "a 503 and no volume left" (l.volumes > 0 || w.broken_after) @ no "a 503 with a container" (l.container = None)
      | 504 -> []
      | _ -> status [])
  | Suspend mode ->
      let set_aside = if mode = "stop" then "exited" else "paused" in
      no "neither as before nor set aside" (List.mem (container_state l) [ Some "running"; Some set_aside ])
      @ no "its record is not its container's" (l.record = container_state l)
      @ no "running, and set aside" (l.record <> Some "running" || l.suspended = None)
      @ no "set aside as something else" (List.mem l.suspended [ None; Some mode ])
      @ if fails w then status [ 500 ] else []
  | Resume mode ->
      let aside = if mode = "stop" then "exited" else "paused" in
      let resumed = a.status = 200 || last in
      no "its record" (List.mem l.record [ Some "running"; Some aside ])
      @ no "running, and set aside" (l.record <> Some "running" || l.suspended = None)
      (* Running for the API only with an agentd that was seen ready; after an
         unpause it is the one of before. *)
      @ no "its record says running" (l.record <> Some "running" || resumed || (mode = "pause" && works w))
      @ no "its record says running, its container does not" (l.record <> Some "running" || container_state l = Some "running")
      (* As it was found, unless Podman stays broken, so that it cannot be
         stopped again: then the file of its start says so. *)
      @ no "not as it was"
          (resumed || w.broken_after || mode = "pause"
          || (container_state l = Some aside && l.suspended = Some mode && not (unfinished t name)))
      @ (if a.status = 200 then incomplete t name l else [])
      @
      if not (fails w) then []
      else if a.status = 200 then no "resumed all the same" (passed_over op words && not w.broken_after)
      else status [ 500 ]

(* And with Podman well, the same request. *)
let wrong_again op w ~words t name (a : answer) l =
  let no what ok = if ok then [] else [ what ] in
  let status l = no (Printf.sprintf "again: %d %s" a.status (String.trim a.body)) (List.mem a.status l) in
  match op with
  | Create | Create_kept | Create_beside -> 
      status [ 200; 201 ] @ List.map (( ^ ) "again: ") (incomplete t name l)
  | Delete -> status [ 204 ] @ no "again: something is left" (nothing l)
  | Resume _ -> status [ 200 ] @ List.map (( ^ ) "again: ") (incomplete t name l)
  (* vx0sdc67: paused, and not marked, it cannot be paused. *)
  | Suspend "pause" when works w && fails w && String.starts_with ~prefix:"pause" words -> status [ 409 ]
  | Suspend mode ->
      status [ 200 ]
      @ no "again: its state" (l.record = Some (if mode = "stop" then "exited" else "paused"))
      @ no "again: not set aside" (l.suspended = Some mode)

(* --- The cases ------------------------------------------------------------ *)

(* Each [sub] in [s]. *)
let replace ~sub ~by s =
  let n = String.length sub and b = Buffer.create 200 in
  let rec go i =
    if i + n > String.length s then Buffer.add_substring b s i (String.length s - i)
    else if String.sub s i n = sub then (
      Buffer.add_string b by;
      go (i + n))
    else (
      Buffer.add_char b s.[i];
      go (i + 1))
  in
  go 0;
  Buffer.contents b

(* A command's words, the same for every control: without its names. *)
let words t key name (c : Standin_state.command) =
  let another = (Spec.Name.of_key (key ^ "-another") :> string) in
  String.concat " " c.args |> replace ~sub:name ~by:"NAME" |> replace ~sub:another ~by:"ANOTHER"
  |> replace ~sub:(Policy.proxy_name t.ctx) ~by:"PROXY"
  |> replace ~sub:(Policy.proxy_id t.ctx) ~by:"ID" |> replace ~sub:key ~by:"KEY"
  (* The rest of a [run] differs at each. *)
  |> fun s -> if String.length s > 80 then String.sub s 0 80 else s

(* But for the time in a "logs --since TIME NAME". *)
let same a b =
  let logs = String.starts_with ~prefix:"logs --since " in
  a = b || (logs a && logs b)

let count = ref 0

let check env op ~broken_after =
  let control key f =
    with_control ~podman_deadline ~speed env @@ fun t ->
    let name = (Spec.Name.of_key key :> string) in
    prepare op t key name;
    let before = look t name in
    forget t;
    f t name ~before
  in
  (* Its own for each case: control's problems are per process, by name. *)
  let key s =
    String.map (function ('a' .. 'z' | '0' .. '9') as c -> c | _ -> '-') (Printf.sprintf "%s %b %s" (title op) broken_after s)
  in
  let commands_of =
    control (key "well") @@ fun t name ~before:_ ->
    well (title op) (act op t (key "well") name);
    List.map (words t (key "well") name) (commands t)
  in
  let n = List.length commands_of in
  let cases =
    List.concat
      (List.mapi
         (fun i w ->
           List.map
             (fun how -> (i + 1, w, { how; broken_after }))
             [ Standin_state.Fail "Error: broken"; Hang; Work_then_hang; Work_then_fail "Error: broken" ])
         commands_of)
  in
  Eio.Fiber.List.map ~max_fibers:16
    (fun (i, expected, w) ->
      incr count;
      let key = key (Printf.sprintf "%d %s" i (way_text w)) in
      let problems =
        try
          control key @@ fun t name ~before ->
          let rules =
            { Standin_state.which = Nth i; how = w.how; deaf = false }
            :: (if w.broken_after then [ { which = From (i + 1); how = Fail "Error: broken too"; deaf = false } ] else [])
          in
          change t (fun s -> { s with rules });
          let a = act op t key name in
          change t (fun s -> { s with rules = [] });
          let met =
            match List.nth_opt (commands t) (i - 1) with
            | Some c when same (words t key name c) expected -> []
            | Some c -> [ "another command was the one: " ^ words t key name c ]
            | None -> [ "there was no such command" ]
          in
          let l = look t name in
          let first = wrong op w ~words:expected ~last:(i = n) t name a l ~before in
          let b = act op t key name in
          if not (others w expected) then Proxy.attach_missing t.ctx;
          met @ first @ as_listed op w ~words:expected a @ wrong_again op w ~words:expected t name b (look t name)
        with
        | Eio.Cancel.Cancelled _ as e -> raise e
        | e -> [ Printexc.to_string e ]
      in
      List.map (fun p -> Printf.sprintf "%s: command %d of %d, podman %s, %s: %s" (title op) i n expected (way_text w) p) problems)
    cases
  |> List.concat

(* A podman that does not end on SIGTERM is killed, and the answer comes. *)
let check_deaf env =
  with_control ~podman_deadline ~speed env @@ fun t ->
  let key = "deaf" in
  let name = (Spec.Name.of_key key :> string) in
  change t (fun s -> { s with rules = [ { which = Words ("run --detach --name " ^ name); how = Work_then_hang; deaf = true } ] });
  let a = create t key in
  change t (fun s -> { s with rules = [] });
  let l = look t name in
  (if a.status = 504 then [] else [ Printf.sprintf "deaf: %d" a.status ])
  @ (if nothing { l with volumes = 0 } then [] else [ "deaf: it left more than volumes" ])
  @ List.map (( ^ ) "deaf, again: ") (well "again" (create t key); incomplete t name (look t name))

let () =
  clear_environment ();
  Eio_main.run @@ fun env ->
  let at_least, problems =
    match Sys.argv with
    | [| _; "create" |] -> (140, check env Create ~broken_after:false @ check_deaf env)
    | [| _; "create-broken" |] -> (140, check env Create ~broken_after:true)
    | [| _; "create-beside" |] -> (100, check env Create_beside ~broken_after:false)
    | [| _; "create-beside-broken" |] -> (100, check env Create_beside ~broken_after:true)
    | [| _; "create-kept" |] -> (100, check env Create_kept ~broken_after:false)
    | [| _; "create-kept-broken" |] -> (100, check env Create_kept ~broken_after:true)
    | [| _; "others" |] ->
        ( 180,
          [ Delete; Suspend "stop"; Suspend "pause"; Resume "stop"; Resume "pause" ]
          |> List.concat_map (fun op -> [ (op, false); (op, true) ])
          |> Eio.Fiber.List.map ~max_fibers:5 (fun (op, broken_after) -> check env op ~broken_after)
          |> List.concat )
    | _ -> failwith "test_faults create|create-kept|create-beside[-broken], or others"
  in
  List.iter prerr_endline problems;
  if problems <> [] then (
    Printf.eprintf "%d problems in %d cases\n" (List.length problems) !count;
    exit 1);
  (* Fewer: the operations are no longer what this was written for. *)
  if !count < at_least then (
    Printf.eprintf "only %d cases\n" !count;
    exit 1);
  Printf.printf "%s: %d cases, Test Successful\n" Sys.argv.(1) !count
