(* control: a local control plane for sandboxes, with a web page.

   It creates sandboxes (agentd in a Podman container, from an image the
   pipeline builds), lists and removes them, and proxies requests to each
   sandbox's agentd, adding that sandbox's bearer token: clients never see
   agentd tokens.

   Its API is versioned (/v1, see sandbox/README.md). Every request needs
   the control plane's token as [Authorization: Bearer TOKEN], API clients
   and the web page alike: the page, served without it, takes it from its
   URL's fragment ([/#token=TOKEN]). The token is kept in the state
   directory, so it survives restarts. Requests must also name an allowed
   Host (against DNS rebinding), and bodies must be JSON.

   It listens on 127.0.0.1, and optionally on a Unix socket.

   Sandboxes outlive the control plane: they are Podman containers labelled
   abscind.sandbox, and their tokens are kept in the state directory. A
   sandbox is created for a client-chosen key (e.g. "project/task"); its
   name derives from the key, which makes creation idempotent. *)

open Cmdliner
open Helpers

let image_default = "localhost/abscind-agent:latest"
let proxy_image_default = "localhost/abscind-proxy:latest"
let label = "abscind.sandbox"

(* The network policy every sandbox of this control at least has (A4), for
   GET /v1/info: "hosts", they reach only the hosts listed in their
   records, through the egress proxy. Each record says its own: "allowlist"
   when, moreover, every model API host it can reach goes through the
   proxy with control's credential (stage b; see Egress.of_spec); "open" for
   sandboxes made before the proxy. A spec can require "allowlist"
   (egress.require). Clients read any value they do not know as "open". *)
let egress = "hosts"

type 'mgr ctx = {
  mgr : 'mgr Eio.Process.mgr;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  client : Cohttp_eio.Client.t;
  state_dir : string;
  image : string;
  proxy_image : string;  (** The egress proxy's own (yp755r7g). *)
  token : string;  (** Never logged. *)
  max_import : int;  (** Bytes: the largest bundle an import takes. *)
  max_export : int;  (** Bytes: the largest bundle an export gives. *)
  transfer_deadline : float;
      (** Seconds: what an export or import may spend in the sandbox,
          under its lock (rypn4hjq). *)
  transfer_idle : float;
      (** Seconds: how long an upload may send nothing, or a download
          take no chunk, before its client is dropped (rypn4hjq). *)
  transfers : (string, unit) Hashtbl.t;
      (** Sandboxes with an export or import under way: one at a time. *)
  fs : Eio.Fs.dir_ty Eio.Path.t;
  injection : bool;
      (** Control keeps the credentials the proxy can set (egress stage b;
          on unless --no-egress-injection). *)
  locks : Locks.t;
      (** Per sandbox name: its mutex and how many fibers hold or await it. *)
  creating : (string, unit) Hashtbl.t;  (** Names being created. *)
  watchers : (int, string -> string -> unit) Hashtbl.t;
      (** The event streams, told of the changes Podman has no event for:
          the event's name, then the sandbox's. *)
  next_watcher : int ref;
}

(* A change of a sandbox that only control knows of: its creation's end
   ("creating" is ours, not Podman's), an "update"; a problem appearing or
   disappearing, "problems". *)
let changed ?(event = "update") ctx name = Hashtbl.iter (fun _ f -> f event name) ctx.watchers

(* Serialises the operations on one sandbox (see [Locks.with_lock]: one
   domain only; across processes, the lock file taken at startup ensures
   there is one control per state directory).

   An operation that raises releases the lock, and the next one on the
   sandbox runs on what it left: a creation's exception is turned into its
   Error, whose cleanup deletes what it made (see put_sandbox); delete
   tolerates any state; suspend and resume act on the container's state as
   they find it; ensure_proxy starts from what runs. *)
let with_lock ctx name f = Locks.with_lock ctx.locks name f

(* --- Podman --------------------------------------------------------------- *)

(* [podman ARGS], returning its stdout, or its stderr as the error. *)
let podman ctx ?stdin args =
  let err = Buffer.create 256 in
  try
    Ok
      (Eio.Process.parse_out ctx.mgr Eio.Buf_read.take_all
         ?stdin:(Option.map Eio.Flow.string_source stdin)
         ~stderr:(Eio.Flow.buffer_sink err) ("podman" :: args))
  with Eio.Exn.Io _ as e ->
    let message = String.trim (Buffer.contents err) in
    Error (if message = "" then Printexc.to_string e else message)

(* [f ()] by [deadline], on control's clock; else [`Timeout]. *)
let by ctx ~deadline f =
  let left = deadline -. Eio.Time.now ctx.clock in
  if left <= 0. then Error `Timeout
  else match Eio.Time.with_timeout_exn ctx.clock left f with r -> r | exception Eio.Time.Timeout -> Error `Timeout

type sandbox = {
  name : string;
  container_id : string;  (** Podman's: a sandbox made again for the same key has another. *)
  key : string option;  (** None for sandboxes made before keys existed. *)
  agent : string;
  mode : string;  (** [http] or [relay]. *)
  image : string;
  labels : (string * string) list;  (** The client's, without ours. *)
  fingerprint : string option;
  state : string;  (** creating, running, paused, exited, deleting; open. *)
  detail : string;  (** Podman's human-readable status. *)
  exit_status : int option;
  created : float;
  expires : float option;
  port : int option;  (** agentd's port on the host's loopback. *)
  volumes_reused : bool;  (** Its volumes were kept from an earlier sandbox. *)
  start_model : string option;  (** The spec's [model]: what its sessions start on. *)
  suspended : string option;
      (** ["stop"] or ["pause"]: set aside on purpose (suspend), so that a
          client can tell it from a crash; [None] otherwise. *)
  sandbox_egress : string;  (** ["hosts"], or ["open"] for older sandboxes. *)
  egress_allow : string list;  (** With ["hosts"], what it may reach. *)
}

(* --- Problems ----------------------------------------------------------------

   What went wrong for a sandbox, for its record ([problems]) and the event
   stream, so that a client can tell a person: a refused host
   ("egress-refused"), the egress proxy down ("proxy-down"). Each has a key,
   its kind and its subject, unique in a sandbox's list and stable while
   the problem lasts; a repeat updates [last] and [count]. An event
   ("problems") when a key appears or disappears, never for a repeat. Kept
   in memory only: a restart of control drops them until they recur. A
   module-level table, like ctx's: control runs on a single domain. *)

type problem = {
  kind : string;
  problem_key : string;
  since : float;
  mutable last : float;
  mutable count : int;
  problem_detail : (string * Yojson.Safe.t) list;
  message : string;  (** For a person; never a credential. *)
}

let problems : (string, (string, problem) Hashtbl.t) Hashtbl.t = Hashtbl.create 16

(* At most this many refused hosts listed per sandbox: an agent probing
   hosts does not grow control's memory without bound. The refusals of
   hosts beyond are counted in one more entry, "egress-refused-more". *)
let max_refused = 64

let problems_json name =
  match Hashtbl.find_opt problems name with
  | None -> `List []
  | Some t ->
      `List
        (Hashtbl.to_seq_values t |> List.of_seq
        |> List.sort (fun a b -> compare (a.since, a.problem_key) (b.since, b.problem_key))
        |> List.map (fun p ->
               `Assoc
                 ([
                    ("key", `String p.problem_key); ("kind", `String p.kind);
                    ("since", `String (iso8601 p.since)); ("last", `String (iso8601 p.last));
                    ("count", `Int p.count); ("message", `String p.message);
                  ]
                 @ if p.problem_detail = [] then [] else [ ("detail", `Assoc p.problem_detail) ])))

let raise_problem ctx name ~kind ~key ?(detail = []) message =
  let t =
    match Hashtbl.find_opt problems name with
    | Some t -> t
    | None ->
        let t = Hashtbl.create 4 in
        Hashtbl.replace problems name t;
        t
  in
  let now = Unix.gettimeofday () in
  match Hashtbl.find_opt t key with
  | Some p ->
      p.last <- now;
      p.count <- p.count + 1
  | None ->
      let refused = Hashtbl.fold (fun _ p n -> if p.kind = "egress-refused" then n + 1 else n) t 0 in
      let kind, key, detail, message =
        if kind = "egress-refused" && refused >= max_refused then
          ( "egress-refused-more", "egress-refused-more", [],
            Printf.sprintf
              "The agent tried more hosts outside this sandbox's egress.allow than are listed (%d); this entry \
               counts the refusals of the others."
              max_refused )
        else (kind, key, detail, message)
      in
      match Hashtbl.find_opt t key with
      | Some p ->
          p.last <- now;
          p.count <- p.count + 1
      | None ->
          Hashtbl.replace t key { kind; problem_key = key; since = now; last = now; count = 1; problem_detail = detail; message };
          Logs.info (fun m -> m "%s: problem %s" name key);
          changed ~event:"problems" ctx name

(* Drops the problems of NAME that [f] selects, with an event if any. *)
let clear_problems ctx name f =
  match Hashtbl.find_opt problems name with
  | None -> ()
  | Some t ->
      let gone = Hashtbl.fold (fun k p acc -> if f p then k :: acc else acc) t [] in
      List.iter (Hashtbl.remove t) gone;
      if Hashtbl.length t = 0 then Hashtbl.remove problems name;
      if gone <> [] then (
        Logs.info (fun m -> m "%s: cleared %s" name (String.concat ", " gone));
        changed ~event:"problems" ctx name)

let sandbox_json s =
  let opt f = function Some x -> f x | None -> `Null in
  `Assoc
    [
      ("id", `String s.name);
      ("key", opt (fun k -> `String k) s.key);
      ("agent", `String s.agent);
      ("mode", `String s.mode);
      ("image", `String s.image);
      ("labels", `Assoc (List.map (fun (k, v) -> (k, `String v)) s.labels));
      ("placement", `String "local");
      ("state", `String s.state);
      ("detail", `String s.detail);
      ("exitStatus", opt (fun c -> `Int c) s.exit_status);
      ("egress", `String s.sandbox_egress);
      ("egressAllow", `List (List.map (fun h -> `String h) s.egress_allow));
      ("createdAt", `String (iso8601 s.created));
      ("expiresAt", opt (fun t -> `String (iso8601 t)) s.expires);
      ("volumesReused", `Bool s.volumes_reused);
      ("model", match s.start_model with Some m -> `String m | None -> `Null);
      ("suspended", match s.suspended with Some m -> `String m | None -> `Null);
      ("problems", problems_json s.name);
    ]

let state_of_podman = function
  | "created" | "configured" | "initialized" -> "creating"
  | "running" -> "running"
  | "paused" -> "paused"
  | "stopping" | "exited" | "stopped" -> "exited"
  | "removing" -> "deleting"
  | other -> other

let parse_container ctx c =
  let name =
    match member "Names" c with Some (`List (`String n :: _)) -> Some n | _ -> None
  in
  let labels =
    match member "Labels" c with
    | Some (`Assoc l) ->
        List.filter_map (function k, `String v -> Some (k, v) | _ -> None) l
    | _ -> []
  in
  let ours k = List.assoc_opt k labels in
  let port =
    match member "Ports" c with
    | Some (`List ports) ->
        List.find_map
          (fun p ->
            match (member "container_port" p, member "host_port" p) with
            | Some (`Int 8787), Some (`Int h) -> Some h
            | _ -> None)
          ports
    | _ -> None
  in
  (* A named container without an Id is output this code does not know:
     an error, rather than an Id that would equal another's. *)
  match (name, string_member "Id" c) with
  | None, _ -> Ok None
  | Some _, None -> Error "podman ps: a container without an Id"
  | Some name, Some container_id ->
      let podman_state = Option.value (string_member "State" c) ~default:"unknown" in
      let detail = Option.value (string_member "Status" c) ~default:"" in
      (* A container Podman created but that is not being created by us
         (e.g. control stopped halfway) will never start on its own. *)
      let state, detail =
        match (Hashtbl.mem ctx.creating name, state_of_podman podman_state) with
        | true, _ -> ("creating", detail)
        | false, "creating" -> ("exited", "never started")
        | false, state -> (state, detail)
      in
      Ok (Some {
        name;
        container_id;
        key = ours "abscind.key";
        agent =
          (match ours "abscind.agent" with
          | Some a -> a
          | None -> Option.value (ours "abscind.adapter") ~default:"?");
        mode = Option.value (ours "abscind.mode") ~default:"http";
        image = Option.value (string_member "Image" c) ~default:"";
        labels =
          List.sort compare
            (List.filter (fun (k, _) -> not (Spec.reserved_label k)) labels);
        fingerprint = ours "abscind.spec";
        state;
        detail;
        exit_status =
          (match (state, member "ExitCode" c) with
          | "exited", Some (`Int code) -> Some code
          | _ -> None);
        created = (match member "Created" c with Some (`Int t) -> float_of_int t | _ -> 0.0);
        expires = Option.bind (ours "abscind.expires-at") Float.of_string_opt;
        port;
        volumes_reused = ours "abscind.volumes-reused" = Some "true";
        start_model = ours "abscind.model";
        (* Labels cannot change after creation: a file in its directory. *)
        suspended =
          (match In_channel.with_open_bin (Filename.concat (Filename.concat ctx.state_dir name) "suspended") In_channel.input_all with
          | ("stop" | "pause") as m -> Some m
          | _ -> None
          | exception Sys_error _ -> None);
        sandbox_egress = Option.value (ours "abscind.egress") ~default:"open";
        egress_allow =
          (match ours "abscind.egress-allow" with
          | Some "" | None -> []
          | Some l -> String.split_on_char ',' l);
      })

let list_sandboxes ctx =
  match podman ctx [ "ps"; "--all"; "--filter"; "label=" ^ label; "--format"; "json" ] with
  | Error _ as e -> e
  | Ok out -> (
      match Yojson.Safe.from_string out with
      | `List containers ->
          List.fold_right
            (fun c acc ->
              match (parse_container ctx c, acc) with
              | Error e, _ | _, Error e -> Error e
              | Ok None, acc -> acc
              | Ok (Some s), Ok l -> Ok (s :: l))
            containers (Ok [])
      | `Null -> Ok []
      | _ -> Error "unexpected output from podman ps"
      | exception Yojson.Json_error e -> Error e)

let find_sandbox ctx name =
  match list_sandboxes ctx with
  | Error _ as e -> e
  | Ok sandboxes -> Ok (List.find_opt (fun s -> s.name = name) sandboxes)

let sandbox_dir ctx name = Filename.concat ctx.state_dir name
let token_file ctx name = Filename.concat (sandbox_dir ctx name) "token"

let read_token ctx name =
  match In_channel.with_open_bin (token_file ctx name) In_channel.input_all with
  | t -> Ok (String.trim t)
  | exception Sys_error _ -> Error ("no token for " ^ name)

(* Every Podman secret of sandbox NAME is called NAME-…; sandbox names
   have a fixed length, so the prefix belongs to it alone. *)
let secret_name name var = name ^ "-secret-" ^ var
let token_secret name = name ^ "-token"

(* --- Egress (A4, stage a) ---------------------------------------------------

   Each sandbox is alone on an internal network of its own (no route out,
   no DNS beyond it), with the egress proxy: [abscind-proxy], from an image
   that has nothing else (it holds every sandbox's credential), in a
   container of control's, also on a network with a route out. The sandbox
   reaches the proxy as egress-proxy:3128 through HTTPS_PROXY, which holds
   its credential; the proxy lets it CONNECT to the hosts of its list only.
   One proxy per control (per state directory), sandboxes coming and going
   through its policy file, which control rewrites; one network per sandbox
   so that the proxy sees each from an address of its own (its limits are
   per address) and sandboxes cannot reach each other. *)

(* The model credentials control holds ({"from": "control"}): files in
   $CREDENTIALS_DIRECTORY (systemd's LoadCredential=, named like the
   variable, possibly prefixed "abscind_" when loaded as a directory),
   kept in memory only, so that no process environment (control's own,
   or the podman commands it runs) holds them; else control's environment. *)
let credentials : (string, string) Hashtbl.t = Hashtbl.create 2

let load_credentials () =
  match Sys.getenv_opt "CREDENTIALS_DIRECTORY" with
  | None | Some "" -> ()
  | Some dir -> (
      match Sys.readdir dir with
      | exception Sys_error e -> Logs.warn (fun m -> m "credentials: %s" e)
      | files ->
          Array.iter
            (fun file ->
              let var =
                if String.starts_with ~prefix:"abscind_" file then String.sub file 8 (String.length file - 8) else file
              in
              if List.mem var Agent.credential_vars then
                match In_channel.with_open_bin (Filename.concat dir file) In_channel.input_all with
                | v when String.trim v <> "" ->
                    Hashtbl.replace credentials var (String.trim v);
                    Logs.info (fun m -> m "credentials: %s loaded" var)
                | _ -> ()
                | exception Sys_error e -> Logs.warn (fun m -> m "credentials: %s" e))
            files)

let credential var =
  match Hashtbl.find_opt credentials var with Some v -> Some v | None -> Sys.getenv_opt var

(* A spec's agent: always known, since the spec was checked. *)
let agent_of (spec : Spec.t) = Option.value (Agent.find spec.agent) ~default:Agent.default

(* Egress's functions, with control's switch and credentials. *)
let secret_value s var = Egress.secret_value ~credential s var
let keep_credential (ctx : _ ctx) agent spec = Egress.keep_credential ~injection:ctx.injection ~credential agent spec
let egress_of (ctx : _ ctx) agent spec = Egress.of_spec ~injection:ctx.injection ~credential agent spec

let proxy_port = 3128
let proxy_alias = "egress-proxy"
let proxy_id ctx = String.sub (Spec.hex_digest ("proxy\000" ^ ctx.state_dir)) 0 12
let proxy_name ctx = "abscind-proxy-" ^ proxy_id ctx
let proxy_out_network ctx = proxy_name ctx
let sandbox_network name = name ^ "-net"
let egress_dir ctx = Filename.concat ctx.state_dir "egress"
(* abscind's CA (Ca): in the egress directory, which the proxy mounts; a
   sandbox gets the certificate alone, never the key. *)
let ca_dir ctx = Filename.concat (egress_dir ctx) "ca"
let ca_in_sandbox = "/etc/abscind/ca.pem"

(* The sandbox's copy of the certificate, which it mounts: there only if it
   uses the CA (Ca.copy). *)
let sandbox_ca_file ctx name = Filename.concat (sandbox_dir ctx name) "ca.pem"

let proxy_token_file ctx name = Filename.concat (sandbox_dir ctx name) "proxy-token"
let egress_allow_file ctx name = Filename.concat (sandbox_dir ctx name) "egress-allow"

(* The hosts whose TLS the proxy terminates for the sandbox: its agent's
   model hosts, when control keeps its credential; none otherwise. *)
let egress_terminate_file ctx name = Filename.concat (sandbox_dir ctx name) "egress-terminate"

(* The credential the proxy sets on the sandbox's model API requests, when
   control keeps it (JSON: the header and its value); 0600, removed with
   the sandbox's directory. *)
let egress_credential_file ctx name = Filename.concat (sandbox_dir ctx name) "egress-credential"
let proxy_secret name var = name ^ "-proxy-" ^ var

(* This machine's own addresses, which the proxy refuses whatever their
   class: from its container it cannot see them. *)
let host_addresses ctx =
  match Eio.Process.parse_out ctx.mgr Eio.Buf_read.take_all [ "ip"; "-j"; "address" ] with
  | out -> (
      match Yojson.Safe.from_string out with
      | `List ifs ->
          List.concat_map
            (fun i ->
              match member "addr_info" i with
              | Some (`List a) -> List.filter_map (string_member "local") a
              | _ -> [])
            ifs
          |> List.sort_uniq compare
      | _ -> []
      | exception Yojson.Json_error _ -> [])
  | exception Eio.Exn.Io _ ->
      Logs.warn (fun m -> m "egress: cannot list this machine's addresses (ip -j address)");
      []

(* One sandbox's entry in the policy, from its files in the state
   directory, typed (Egress_policy, shared with the proxy, Q3) and checked
   with the proxy's own reader: [Ok None] while it is being created (its
   files not all written yet). *)
let policy_entry ctx name =
  let ( let* ) = Result.bind in
  let rec all f = function
    | [] -> Ok []
    | x :: rest ->
        let* y = f x in
        let* ys = all f rest in
        Ok (y :: ys)
  in
  match (read_file (proxy_token_file ctx name), read_file (egress_allow_file ctx name)) with
  | Some token, Some _ when String.trim token = "" -> Error `Token_lost
  | Some token, Some allow ->
      let invalid e = Error (`Invalid e) in
      let* allow =
        all
          (fun l -> match Egress_policy.pattern_of_string l with Ok p -> Ok p | Error e -> invalid ("allow: " ^ e))
          (lines allow)
      in
      let* terminate =
        all
          (fun h -> match Egress_policy.normalize_name h with Some h -> Ok h | None -> invalid ("terminate: not a host name: " ^ h))
          (Option.fold ~none:[] ~some:lines (read_file (egress_terminate_file ctx name)))
      in
      (* Never quoted in a reason: a secret. *)
      let* credential =
        match read_file (egress_credential_file ctx name) with
        | None -> Ok None
        | Some text -> (
            match Yojson.Safe.from_string text with
            | exception Yojson.Json_error _ -> invalid "credential: not JSON"
            | c -> (
                match (string_member "header" c, string_member "value" c) with
                | Some h, Some v -> Ok (Some (h, v))
                | _ -> invalid "credential: a header and a value"))
      in
      let s = { Egress_policy.name; token = String.trim token; allow; terminate; credential } in
      (* The proxy's rules for an entry (the credential's form among them),
         applied here, so that a bad entry is this sandbox's problem and
         not a policy the proxy reads without it. *)
      let* _ =
        match Egress_policy.policy_of_json (Egress_policy.policy_to_json { sandboxes = [ s ]; deny_addresses = [] }) with
        | Ok p -> Ok p
        | Error e -> invalid e
      in
      Ok (Some s)
  | _ -> Ok None

(* The proxy's policy, from the sandboxes' directories, written whole and
   renamed into place. The addresses are listed first, since that waits;
   the rest does not, so that two writers cannot interleave.

   A sandbox whose files do not make a valid entry is left out (denied
   everything) with a problem saying why. If the policy as a whole cannot
   be written (a host address that does not parse, a write that fails, or
   what control built not reading back, which is a bug of ours), nothing is
   written: the proxy keeps applying the previous policy, so a sandbox
   created since is denied everything and one deleted since is still
   admitted. That is logged as an error at each try (each minute) and is a
   problem on every sandbox until the next write succeeds. *)
let write_policy ctx =
  let deny = host_addresses ctx in
  match Sys.readdir ctx.state_dir |> Array.to_list |> List.sort compare |> List.filter valid_name with
  | exception ((Unix.Unix_error _ | Sys_error _) as e) -> Error ("egress policy: " ^ Files.message e)
  | names -> (
      let stale reason =
        Logs.err (fun m ->
            m "egress policy not written (the previous one still applies; retried each minute): %s" reason);
        List.iter
          (fun name ->
            raise_problem ctx name ~kind:"egress-policy-stale" ~key:"egress-policy-stale"
              ~detail:[ ("reason", `String reason) ]
              "Control could not write the egress proxy's policy, so the proxy still applies the previous \
               one: a sandbox created since is denied everything, and one deleted since is still admitted. \
               Control retries every minute; its log says why.")
          names;
        Error ("egress policy: " ^ reason)
      in
      let sandboxes =
        List.filter_map
          (fun name ->
            match policy_entry ctx name with
            | Ok entry ->
                clear_problems ctx name (fun p -> p.kind = "egress-policy-invalid");
                entry
            | Error `Token_lost ->
                Logs.warn (fun m -> m "%s: its proxy token is empty; left out of the egress policy" name);
                raise_problem ctx name ~kind:"proxy-token-lost" ~key:"proxy-token-lost"
                  "Control's copy of this sandbox's proxy token is empty (a file a crash emptied), so the \
                   egress proxy refuses all its traffic. Recreate the sandbox: DELETE with keepVolume=1 (a plain \
                   DELETE also removes its volumes, the workspace among them), then PUT.";
                None
            | Error (`Invalid reason) ->
                Logs.err (fun m -> m "%s: left out of the egress policy (denied everything): %s" name reason);
                raise_problem ctx name ~kind:"egress-policy-invalid" ~key:"egress-policy-invalid"
                  ~detail:[ ("reason", `String reason) ]
                  (Printf.sprintf
                     "Control's files for this sandbox do not make a valid egress policy entry (%s), so it is \
                      left out of the proxy's policy and denied everything. Recreate the sandbox: DELETE with \
                      keepVolume=1, then PUT."
                     reason);
                None)
          names
      in
      match List.map (fun a -> Eio_unix.Net.Ipaddr.of_unix (Unix.inet_addr_of_string a)) deny with
      | exception Failure _ -> stale "one of this machine's addresses does not parse"
      | deny_addresses -> (
          let json = Egress_policy.policy_to_json { sandboxes; deny_addresses } in
          match Egress_policy.policy_of_json json with
          | Error e -> stale ("a bug: the policy control built does not read back: " ^ e)
          | Ok _ -> (
              match mkdir_p (egress_dir ctx) 0o700 with
              | exception ((Unix.Unix_error _ | Sys_error _) as e) -> stale (Files.message e)
              | () -> (
                  match write_private (Filename.concat (egress_dir ctx) "policy.json") (Yojson.Safe.to_string json) with
                  | Error e -> stale e
                  | Ok () ->
                      List.iter (fun name -> clear_problems ctx name (fun p -> p.kind = "egress-policy-stale")) names;
                      Ok ()))))

let image_id ctx image =
  Result.map String.trim (podman ctx [ "image"; "inspect"; "--format"; "{{.Id}}"; image ])

(* Containers' logs (S6): every container control runs (sandboxes and the
   proxy) logs with the k8s-file driver, at most [log_max_size] each,
   whatever the host's default driver: the agent writes its adapter's
   stderr and provokes the proxy's refusal lines. Each log is then a file
   of its own, outside the user's journal, read through [podman logs] as
   before; past the size, conmon truncates it and the oldest lines go.
   journald, the default on many hosts, would ignore the size, and put the
   lines in the user's journal under control's own unit: one size limit
   and one rate budget for control, the proxy and every sandbox, so that a
   flooding agent could push control's own record out (Ilias chose k8s-file
   on 2kqakabr). What a truncation can lose: a problem line of the proxy's
   that control's follower was about to read (problems are reports, and
   recur); not agentd's readiness line, read from the start, long before
   16 MiB; GET .../logs gives what is left. *)
let log_driver = "k8s-file"
let log_max_size = "16mb"
let log_args = [ "--log-driver"; log_driver; "--log-opt"; "max-size=" ^ log_max_size ]

(* An image's label [l], if it has one. *)
let image_label ctx image l =
  match podman ctx [ "image"; "inspect"; "--format"; Printf.sprintf "{{index .Config.Labels %S}}" l; image ] with
  | Ok out -> ( match String.trim out with "" | "<no value>" -> None | n -> Some n)
  | Error _ -> None

let image_exists ctx image = Result.is_ok (podman ctx [ "image"; "exists"; image ])

(* The interface number an image's agentd speaks (from agent/PROTOCOL), if
   it has one; and the one an egress proxy's speaks (agent/PROXY_PROTOCOL:
   its options and files, its readiness line and facts). Two numbers, so
   that a change of one interface neither restarts the proxy for nothing
   nor refuses the agent images. *)
let image_protocol ctx image = image_label ctx image "abscind.protocol"
let proxy_label = "abscind.proxy-protocol"
let proxy_image_protocol ctx = image_label ctx ctx.proxy_image proxy_label

(* Control and an image must speak the same interface (the flags, files and
   variables control gives the image's agentd): an image built from another
   commit's agent/PROTOCOL is refused, naming both. *)
let check_image ctx image =
  match image_protocol ctx image with
  | Some n when n = Protocol.number -> Ok ()
  | Some n ->
      Error
        (Printf.sprintf
           "image %s speaks interface %s; this control speaks interface %s: rebuild one of them from the same \
            commit (the image with the pipeline or, if it derives from abscind's image, on the current one)"
           image n Protocol.number)
  | None ->
      Error
        (Printf.sprintf
           "image %s has no abscind.protocol label (built before version checks, or by hand without \
            --build-arg ABSCIND_PROTOCOL): this control needs interface %s; rebuild it with the pipeline (or, \
            if it derives from abscind's image, on the current one)"
           image Protocol.number)

let check_proxy_image ctx =
  let image = ctx.proxy_image in
  if not (image_exists ctx image) then
    Error (Printf.sprintf "the egress proxy's image %s not found: build it with the pipeline (sandbox/)" image)
  else
    match proxy_image_protocol ctx with
    | Some n when n = Protocol.proxy_number -> Ok ()
    | Some n ->
        Error
          (Printf.sprintf
             "the egress proxy's image %s speaks interface %s; this control speaks interface %s: rebuild one of them \
              from the same commit (the image with the pipeline)"
             image n Protocol.proxy_number)
    | None ->
        Error
          (Printf.sprintf
             "%s is not an egress proxy's image (it has no %s label): build localhost/abscind-proxy with the pipeline"
             image proxy_label)

(* Sandboxes created before control forced [log_driver] (S6) keep the
   driver they were made with, journald on many hosts: their logs are not
   bounded, and share the user's journal with control's own. Said at
   start, once, in one warning naming them and a problem on each, which
   goes when the sandbox is deleted (recreating it bounds its log). *)
let old_log_drivers ctx =
  match list_sandboxes ctx with
  | Error e -> Logs.warn (fun m -> m "containers' logs: could not list the sandboxes: %s" e)
  | Ok l -> (
      let old =
        List.filter_map
          (fun s ->
            match podman ctx [ "inspect"; "--format"; "{{.HostConfig.LogConfig.Type}}"; s.name ] with
            | Ok d when String.trim d <> log_driver -> Some (s.name, String.trim d)
            | _ -> None)
          l
      in
      List.iter
        (fun (name, driver) ->
          raise_problem ctx name ~kind:"log-unbounded" ~key:"log-unbounded"
            ~detail:[ ("driver", `String driver) ]
            (Printf.sprintf
               "this sandbox was created with Podman's %s log driver, before control used %s with a size: its log \
                is not bounded%s. Recreate it to bound it (DELETE …?keepVolume=1, then PUT, keeps its workspace)."
               driver log_driver
               (if driver = "journald" then " (journald ignores the size), and shares the user's journal with control's log"
                else "")))
        old;
      match old with
      | [] -> ()
      | _ ->
          Logs.warn (fun m ->
              m "containers' logs: %d sandbox(es) created before %s was used, their logs unbounded until recreated: %s"
                (List.length old) log_driver
                (String.concat ", " (List.map (fun (n, d) -> n ^ " (" ^ d ^ ")") old))))

(* Attaches a sandbox's network to the proxy, as egress-proxy. *)
let connect_proxy ctx net =
  match podman ctx [ "network"; "connect"; "--alias"; proxy_alias; net; proxy_name ctx ] with
  | Ok _ -> Ok ()
  | Error e when contains e "already" -> Ok ()
  | Error e -> Error ("egress: " ^ e)

(* Removes a sandbox's network, detached from the proxy first: [podman
   network rm --force] would remove the proxy with it. *)
let remove_network ctx (name : Spec.Name.t) =
  let net = sandbox_network (name :> string) in
  ignore (podman ctx [ "network"; "disconnect"; "--force"; net; proxy_name ctx ]);
  ignore (podman ctx [ "network"; "rm"; net ])

(* The proxy's network out names Podman's DNS forwarder as its server
   (Proxy_dns says why). Podman records the forwarder once its rootless
   network namespace exists, in a file that is not an interface of Podman's:
   if it cannot be read, nothing is changed, and the lookups of the minute
   loop tell whether that matters. Rootful Podman has no forwarder and no
   such file: nothing to do. A failure is logged when it appears, never
   returned: the proxy runs. Under the proxy's lock. *)
let podman_run_root = ref None
let proxy_dns_not_set = ref None

let set_proxy_dns ctx =
  let ( let* ) = Result.bind in
  let root =
    match !podman_run_root with
    | Some r -> Ok r
    | None ->
        let* out = podman ctx [ "info"; "--format"; "{{.Host.Security.Rootless}} {{.Store.RunRoot}}" ] in
        let out = String.trim out in
        let* r =
          if String.starts_with ~prefix:"false " out then Ok None
          else if String.starts_with ~prefix:"true /" out then Ok (Some (String.sub out 5 (String.length out - 5)))
          else Error ("podman info: " ^ out)
        in
        podman_run_root := Some r;
        Ok r
  in
  let out = proxy_out_network ctx in
  let outcome =
    match root with
    | Error e -> Proxy_dns.Not_set e
    | Ok None -> Unchanged
    | Ok (Some root) ->
        Proxy_dns.ensure
          ~forwarders:(fun () ->
            match In_channel.with_open_bin (root ^ "/networks/rootless-netns/info.json") In_channel.input_all with
            | text -> Proxy_dns.forwarders text
            | exception Sys_error e -> Error e)
          ~servers:(fun () -> Result.bind (podman ctx [ "network"; "inspect"; out ]) Proxy_dns.servers)
          ~update:(fun args -> Result.map ignore (podman ctx ([ "network"; "update" ] @ args @ [ out ])))
  in
  match outcome with
  | Unchanged -> proxy_dns_not_set := None
  | Set { now; before } ->
      proxy_dns_not_set := None;
      Logs.info (fun m ->
          m "egress proxy: its network's DNS server set to %s (was %s)" (String.concat ", " now)
            (if before = [] then "none" else String.concat ", " before))
  | Not_set e ->
      if !proxy_dns_not_set <> Some e then
        Logs.warn (fun m -> m "egress proxy: its network's DNS server not checked or set: %s" (Log_text.shown ~max:300 e));
      proxy_dns_not_set := Some e

(* Whether the proxy resolves a model host. *)
let proxy_dns_host = List.hd Agent.claude.model_hosts

let proxy_lookup ctx =
  (* The command's own bound is 5 s: past 10, it is Podman that hangs. *)
  match
    by ctx ~deadline:(Eio.Time.now ctx.clock +. 10.0) (fun () ->
        Result.map_error (fun e -> `Failed e) (podman ctx ([ "exec"; proxy_name ctx ] @ Proxy_dns.lookup_command proxy_dns_host)))
  with
  | Ok out -> Proxy_dns.lookup_of (Ok out)
  | Error (`Failed e) -> Proxy_dns.lookup_of (Error e)
  | Error `Timeout -> Proxy_dns.lookup_of (Error "podman exec did not end within 10 s")

(* Raises or clears "ca-replaced" on a sandbox in [state], by its copy of the
   CA and the [present] one; whether it is raised. *)
let check_sandbox_ca ctx ~present ~state name =
  let outdated = Ca.outdated ~present ~copy:(Ca.read (sandbox_ca_file ctx name)) ~state in
  if outdated then
    raise_problem ctx name ~kind:"ca-replaced" ~key:"ca-replaced"
      "abscind's CA was replaced since this sandbox started: its agent does not trust the egress proxy for the \
       model API, so its calls there fail. Suspend it with mode=stop (add force=1 if a turn is in progress), then \
       resume it: it then trusts the new CA, its workspace and settings kept. A pause does not help."
  else clear_problems ctx name (fun p -> p.kind = "ca-replaced");
  outdated

(* The same on every sandbox: the names of those that trust another CA. What
   cannot be read changes nothing. *)
let check_sandboxes_ca ctx =
  match (Ca.read (Ca.cert_file (ca_dir ctx)), list_sandboxes ctx) with
  | None, _ -> Error "no certificate"
  | _, Error e -> Error e
  | Some present, Ok l ->
      Ok (List.filter_map (fun s -> if check_sandbox_ca ctx ~present ~state:s.state s.name then Some s.name else None) l)

(* Whether the proxy's container runs, from whatever image. *)
let proxy_running ctx =
  match podman ctx [ "inspect"; "--format"; "{{.State.Running}}"; proxy_name ctx ] with
  | Ok out -> String.trim out = "true"
  | Error _ -> false

(* The proxy runs, from its image: started, or started again when it
   stopped or the image changed, its sandboxes' networks attached again. The
   errors say which proxy there is:
   - [`Image]: the image was refused or is missing, found before anything was
     touched: a proxy that ran still runs;
   - [`Down]: the new one could not be started, or not wholly (its networks,
     its readiness). It is removed, so that the next pass starts again from
     nothing, and does not take a proxy without its networks for a good one.
   Its network's DNS server is set also when it already runs: a sandbox's
   creation, which calls this, then creates a network, and that is when
   aardvark-dns reloads. *)
let ensure_proxy ctx =
  let ( let* ) = Result.bind in
  with_lock ctx (proxy_name ctx) @@ fun () ->
  let p = proxy_name ctx in
  let remove () = ignore (podman ctx [ "rm"; "--force"; "--time"; "2"; p ]) in
  let start want =
    let out = proxy_out_network ctx in
    let* () =
      if Result.is_ok (podman ctx [ "network"; "exists"; out ]) then Ok ()
      else Result.map ignore (podman ctx [ "network"; "create"; "--label"; "abscind.proxy-out=" ^ proxy_id ctx; out ])
    in
    let* () = write_policy ctx in
    let* _ =
      podman ctx
        ([
          "run"; "--detach"; "--name"; p; "--label"; "abscind.proxy=" ^ proxy_id ctx;
          "--network"; out; "--init"; "--user"; "0"; "--cap-drop=all";
          "--security-opt"; "no-new-privileges"; "--read-only";
          "--memory"; "256m"; "--pids-limit"; "256";
        ]
        @ log_args
        @ [
          "--volume"; egress_dir ctx ^ ":/etc/abscind-egress:ro";
          want;
          "--policy"; "/etc/abscind-egress/policy.json"; "--port"; string_of_int proxy_port;
          "--ca"; "/etc/abscind-egress/ca";
        ])
    in
    set_proxy_dns ctx;
    let* nets =
      podman ctx [ "network"; "ls"; "--filter"; "label=abscind.egress-of=" ^ proxy_id ctx; "--format"; "{{.Name}}" ]
    in
    List.iter
      (fun n -> match connect_proxy ctx n with Ok () -> () | Error e -> Logs.warn (fun m -> m "%s" e))
      (lines nets);
    let rec wait n =
      match podman ctx [ "logs"; p ] with
      | Ok o when contains o "PROXY_READY" -> Ok ()
      | _ when n = 0 ->
          let logs = Result.value (podman ctx [ "logs"; p ]) ~default:"" in
          Error ("the egress proxy did not start:\n" ^ logs)
      | _ ->
          Eio.Time.sleep ctx.clock 0.2;
          wait (n - 1)
    in
    wait 50
  in
  match
    let* () = check_proxy_image ctx in
    image_id ctx ctx.proxy_image
  with
  | Error e -> Error (`Image e)
  | Ok want -> (
      (* The log driver too: a proxy started by an earlier control, with the
         host's default, is replaced once (S6). *)
      match podman ctx [ "inspect"; "--format"; "{{.State.Running}} {{.Image}} {{.HostConfig.LogConfig.Type}}"; p ] with
      | Ok out when String.trim out = String.concat " " [ "true"; want; log_driver ] ->
          set_proxy_dns ctx;
          Ok ()
      | _ -> (
          remove ();
          match start want with
          | Error e ->
              remove ();
              Error (`Down e)
          | Ok () ->
              Logs.info (fun m -> m "egress proxy %s started" p);
              (* A new proxy reads the policy afresh and says again what it
                 leaves out. *)
              Hashtbl.to_seq_keys problems |> List.of_seq
              |> List.iter (fun name -> clear_problems ctx name (fun p -> p.kind = "egress-policy-unread"));
              Ok ()))

(* One line of the proxy's output: a fact for a sandbox's problems, or
   anything else, ignored. The facts are on the proxy's stdout and its log
   on stderr, which [podman logs] keeps apart with the default log driver;
   a driver that merges them is still safe: a log line starts with its own
   text, never the prefix, and a reported host holds no newline (it comes
   from the CONNECT line, normalised). *)
let proxy_fact ctx line =
  let prefix = "ABSCIND_PROBLEM " in
  if String.starts_with ~prefix line then
    let json = String.sub line (String.length prefix) (String.length line - String.length prefix) in
    match Yojson.Safe.from_string json with
    | exception Yojson.Json_error _ -> ()
    | j -> (
        match (string_member "kind" j, string_member "sandbox" j, string_member "host" j, member "port" j) with
        | Some "egress-refused", Some name, Some host, Some (`Int port)
          when valid_name name && String.length host <= 253 ->
            (* A reason the proxy gives (none from proxies before it):
               "terminated-port", a model host the proxy sets control's
               credential for, on another port than 443. *)
            let terminated_port = string_member "reason" j = Some "terminated-port" in
            raise_problem ctx name ~kind:"egress-refused"
              ~key:(Printf.sprintf "egress-refused:%s:%d" host port)
              ~detail:
                ([ ("host", `String host); ("port", `Int port) ]
                @ if terminated_port then [ ("reason", `String "terminated-port") ] else [])
              (if terminated_port then
                 Printf.sprintf
                   "The agent tried to reach %s:%d. This sandbox reaches %s on port 443 only, where control \
                    sets its credential; on another port it would be a plain tunnel. Remove the spec's \
                    egress.allow entry that covers %s:%d."
                   host port host host port
               else
                 Printf.sprintf
                   "The agent tried to reach %s:%d, which is not in this sandbox's egress.allow. If it needs \
                    that host, add it to the spec's egress.allow and recreate the sandbox."
                   host port)
        (* What the model API said to the credential control keeps for the
           sandbox (egress stage b): problems until a request succeeds. *)
        (* The proxy left this sandbox's entry out of its policy (Q3):
           usually a proxy older than control, from an older image. *)
        | Some "egress-policy-invalid", Some name, _, _ when valid_name name ->
            let reason =
              match string_member "reason" j with
              | Some r -> Log_text.shown r
              | None -> ""
            in
            raise_problem ctx name ~kind:"egress-policy-unread" ~key:"egress-policy-unread"
              ~detail:[ ("reason", `String reason) ]
              (Printf.sprintf
                 "The egress proxy could not read this sandbox's entry in its policy (%s), so it denies it \
                  everything. Usually the proxy is older than control: rebuild its image, %s, with the \
                  pipeline."
                 reason ctx.proxy_image)
        | Some "egress-policy-newer", _, _, _ ->
            Logs.warn (fun m ->
                m "egress proxy: the policy's format is newer than it reads (%s): rebuild its image, %s"
                  (Yojson.Safe.to_string j) ctx.proxy_image)
        | Some "model-credential-rejected", Some name, _, _ when valid_name name ->
            let status = match member "status" j with Some (`Int s) -> s | _ -> 401 in
            raise_problem ctx name ~kind:"model-credential-rejected" ~key:"model-credential-rejected"
              ~detail:[ ("status", `Int status) ]
              (Printf.sprintf
                 "The model API rejected the credential control holds for this sandbox (HTTP %d): the agent \
                  cannot work. Renew it (the spec's secret, or the variable in control's environment) and \
                  recreate the sandbox."
                 status)
        | Some "model-quota", Some name, _, _ when valid_name name ->
            let retry =
              match string_member "retryAfter" j with Some r when String.length r <= 64 -> Some (Log_text.shown r) | _ -> None
            in
            raise_problem ctx name ~kind:"model-quota" ~key:"model-quota"
              ~detail:(match retry with Some r -> [ ("retryAfter", `String r) ] | None -> [])
              (Printf.sprintf
                 "The model API refused this sandbox's requests for its quota or rate limits (HTTP 429)%s. It \
                  clears with the next request that succeeds."
                 (match retry with Some r -> "; retry after " ^ r | None -> ""))
        | Some "model-ok", Some name, _, _ when valid_name name ->
            clear_problems ctx name (fun p -> p.kind = "model-credential-rejected" || p.kind = "model-quota")
        | _ -> ())

let workspace_volume name = name ^ "-workspace"
let agent_volume name = name ^ "-claude"

(* Remove everything a sandbox owns. Each step is attempted whatever
   happened to the previous ones. Without [container], only its leftovers
   (secrets, token), never a running container. *)
let delete_sandbox ?(keep_volumes = false) ?(container = true) ?(quiet = false) ctx (checked : Spec.Name.t) =
  let name = (checked :> string) in
  let rm args = ignore (podman ctx args) in
  if container then rm [ "rm"; "--force"; "--time"; "5"; name ];
  remove_network ctx checked;
  (match podman ctx [ "secret"; "ls"; "--format"; "{{.Name}}" ] with
  | Ok out ->
      String.split_on_char '\n' out
      |> List.iter (fun s ->
             if String.starts_with ~prefix:(name ^ "-") s then rm [ "secret"; "rm"; s ])
  | Error _ -> ());
  if not keep_volumes then (
    rm [ "volume"; "rm"; workspace_volume name ];
    rm [ "volume"; "rm"; agent_volume name ]);
  rm_rf (sandbox_dir ctx name);
  (* Its problems go with it; Podman's remove event says it is gone. *)
  Hashtbl.remove problems name;
  Result.iter_error (fun e -> Logs.warn (fun m -> m "%s" e)) (write_policy ctx);
  if not quiet then
    Logs.info (fun m -> m "deleted %s%s" name (if keep_volumes then " (volumes kept)" else ""))

let volume_exists ctx v = Result.is_ok (podman ctx [ "volume"; "exists"; v ])

(* --- Models (ja0m2z73) ----------------------------------------------------

   What each agent's API lists, asked by control (on the host) with the
   credential in its own environment, refreshed hourly in the background;
   GET /v1/info offers the agent's aliases first, then those. Kept in
   memory: a restart asks again. *)

let models_cache : (string, Models.model list) Hashtbl.t = Hashtbl.create 2
let models_fetched : (string, float) Hashtbl.t = Hashtbl.create 2

(* After a success, an hour; after a failure, five minutes. *)
let models_refresh = 3600.
let models_retry = 300.

(* A client for HTTPS, verifying hosts against the system's CAs. *)
let https_client net =
  match Ca_certs.authenticator () with
  | Error (`Msg e) -> Error ("the system's CAs: " ^ e)
  | Ok authenticator -> (
      Lazy.force Ca.rng;
      match Tls.Config.client ~authenticator () with
      | Error (`Msg e) -> Error e
      | Ok config ->
          let https uri raw =
            let host =
              Option.bind (Uri.host uri) (fun h -> Result.to_option (Result.bind (Domain_name.of_string h) Domain_name.host))
            in
            Tls_eio.client_of_flow config ?host raw
          in
          Ok (Cohttp_eio.Client.make ~https:(Some https) net))

(* The agent's credential in control's environment, as the header its API
   takes. *)
let api_credential (agent : Agent.t) =
  List.find_map
    (fun (c : Agent.credential) ->
      match credential c.var with
      | Some v when v <> "" && not (String.exists (fun ch -> ch < ' ' || ch = '\127') v) ->
          Some (match c.inject with `Bearer -> ("authorization", "Bearer " ^ v) | `Header h -> (String.lowercase_ascii h, v))
      | _ -> None)
    agent.credentials

(* All pages of the agent's model list. Errors never quote the request
   (its headers hold the credential). *)
let fetch_models ~client ~clock (agent : Agent.t) =
  match (agent.models_api, api_credential agent) with
  | None, _ -> Error "no model API"
  | _, None -> Error "no credential in control's environment"
  | Some (url, headers), Some credential ->
      let rec pages after acc n =
        if n = 0 then Error "more than 10 pages"
        else
          let uri =
            Uri.add_query_params' (Uri.of_string url)
              (("limit", "1000") :: (match after with Some a -> [ ("after_id", a) ] | None -> []))
          in
          match
            Eio.Time.with_timeout_exn clock 15. (fun () ->
                Eio.Switch.run @@ fun sw ->
                let response, body =
                  Cohttp_eio.Client.call client ~sw ~headers:(Http.Header.of_list (credential :: headers)) `GET uri
                in
                (Http.Response.status response, Eio.Buf_read.(of_flow ~max_size:(4 * 1024 * 1024) body |> take_all)))
          with
          | exception Eio.Time.Timeout -> Error "no answer within 15 s"
          | exception (Eio.Cancel.Cancelled _ as e) -> raise e
          (* Anything else (TLS, HTTP parsing, I/O) is this fetch's failure,
             never control's: this runs in a daemon of control's switch. *)
          | exception _ -> Error "the connection failed"
          | `OK, text -> (
              match Models.page_of_json (Yojson.Safe.from_string text) with
              | exception Yojson.Json_error _ -> Error "not JSON"
              | Error e -> Error e
              | Ok (models, None) -> Ok (acc @ models)
              | Ok (models, Some next) -> pages (Some next) (acc @ models) (n - 1))
          | status, _ -> Error ("HTTP " ^ Http.Status.to_string status)
      in
      pages None [] 10

(* Refreshes the lists that are due. *)
let refresh_models ~client ~clock =
  let now = Unix.gettimeofday () in
  List.iter
    (fun (agent : Agent.t) ->
      let due =
        match Hashtbl.find_opt models_fetched agent.name with
        | None -> true
        | Some t -> now -. t > if Hashtbl.mem models_cache agent.name then models_refresh else models_retry
      in
      if agent.models_api <> None && due then (
        Hashtbl.replace models_fetched agent.name now;
        match fetch_models ~client ~clock agent with
        | Ok models ->
            Hashtbl.replace models_cache agent.name models;
            Logs.info (fun m -> m "models: %s's API lists %d" agent.name (List.length models))
        | Error e ->
            Logs.warn (fun m ->
                m "models: %s's API: %s (%s)" agent.name e
                  (if Hashtbl.mem models_cache agent.name then "keeping the last list" else "offering its aliases"))))
    Agent.all

(* The models to offer for an agent: its aliases, then its API's list
   when control has one; [None] when it has neither. *)
let models_for (a : Agent.t) =
  match Hashtbl.find_opt models_cache a.name with
  | Some l -> Some (Models.merge ~aliases:a.aliases l, "api")
  | None when a.aliases <> [] -> Some (Models.merge ~aliases:a.aliases [], "aliases")
  | None -> None

(* GET /v1/info's [agents]. *)
let agents_json () =
  `List
    (List.map
       (fun (a : Agent.t) ->
         let models, source =
           match models_for a with
           | Some (l, source) -> (`List (List.map Models.to_json l), `String source)
           | None -> (`Null, `Null)
         in
         let vars cs = `List (List.map (fun (c : Agent.credential) -> `String c.var) cs) in
         `Assoc
           [
             ("name", `String a.name);
             ("credentials", vars a.credentials);
             ( "injectable",
               vars (if Agent.injectable a then List.filter (fun (c : Agent.credential) -> c.placeholder <> None) a.credentials else []) );
             ("modelHosts", `List (List.map (fun h -> `String h) a.model_hosts));
             ("models", models);
             ("defaultModel", match a.default_model with Some m -> `String m | None -> `Null);
             ("modelsSource", source);
           ])
       Agent.all)

let start_sandbox (ctx : _ ctx) ~(name : Spec.Name.t) ~key ~image ~fingerprint (spec : Spec.t) =
  let checked = name in
  let name = (checked :> string) in
  let ( let* ) = Result.bind in
  let* () =
    if image_exists ctx image then Ok ()
    else
      Error
        (Printf.sprintf "image %s not found: build it with the pipeline (sandbox/)" image)
  in
  (* 1. agentd's token: a file for us, a Podman secret for the container
        (through stdin, never on a command line). *)
  let token = random_hex 32 in
  (* mkdir_p raises; the creation turns that into its Error (put_sandbox). *)
  mkdir_p (sandbox_dir ctx name) 0o700;
  let* () = write_private (token_file ctx name) token in
  let* _ = podman ctx ~stdin:token [ "secret"; "create"; token_secret name; "-" ] in
  let agent = agent_of spec in
  (* The credential control keeps: the sandbox gets a placeholder, the
     proxy sets the real one. *)
  let kept =
    Option.bind (keep_credential ctx agent spec) (fun (c : Agent.credential) ->
        match (c.placeholder, List.assoc_opt c.var spec.secrets) with
        | Some placeholder, Some s -> Some (c, placeholder (), secret_value s c.var)
        | _ -> None)
  in
  let sandbox_egress = Egress.label (egress_of ctx agent spec) in
  let* () =
    match kept with
    | None -> ( try Ok (Sys.remove (egress_credential_file ctx name)) with Sys_error _ -> Ok ())
    | Some (c, _, real) ->
      let header, value =
        match c.inject with `Bearer -> ("authorization", "Bearer " ^ real) | `Header h -> (String.lowercase_ascii h, real)
      in
      write_private (egress_credential_file ctx name)
        (Yojson.Safe.to_string (`Assoc [ ("header", `String header); ("value", `String value) ]))
  in
  (* 2. The spec's secrets: given values, or ours ({"from": "control"},
        checked by put_sandbox); the placeholder instead of a kept one. *)
  let* secret_args =
    List.fold_left
      (fun acc (var, (s : Spec.secret)) ->
        let* args = acc in
        let secret = secret_name name var in
        let value =
          match kept with
          | Some (c, placeholder, _) when c.var = var -> placeholder
          | _ -> secret_value s var
        in
        let* _ = podman ctx ~stdin:value [ "secret"; "create"; secret; "-" ] in
        let how =
          match s.mode with
          | Env -> ",type=env,target=" ^ var
          | File -> ",type=mount,target=" ^ var ^ ",mode=0400,uid=1000"
        in
        Ok (args @ [ "--secret"; secret ^ how ]))
      (Ok []) spec.secrets
  in
  (* 3. Its volumes, labelled so that kept ones can be listed; existing
        ones are those an earlier sandbox of this key left. *)
  let reused = volume_exists ctx (workspace_volume name) in
  let* () =
    List.fold_left
      (fun acc v ->
        let* () = acc in
        if volume_exists ctx v then Ok ()
        else
          let* _ =
            podman ctx
              ([ "volume"; "create" ]
              @ List.concat_map
                  (fun (k, v) -> [ "--label"; k ^ "=" ^ v ])
                  ([ ("abscind.volume-of", name); ("abscind.key", key) ] @ spec.labels)
              @ [ v ])
          in
          Ok ())
      (Ok ()) [ workspace_volume name; agent_volume name ]
  in
  (* 4. Egress: the sandbox's credential and hosts for the proxy, its
        network, attached to the proxy; HTTPS_PROXY as secrets (it holds
        the credential). *)
  let allow = List.sort_uniq compare (agent.model_hosts @ Spec.egress_allow_text spec) in
  let proxy_token = random_hex 24 in
  let* () = write_private (proxy_token_file ctx name) proxy_token in
  let* () = write_private (egress_allow_file ctx name) (String.concat "\n" allow) in
  let* () =
    write_private (egress_terminate_file ctx name)
      (String.concat "\n" (if kept <> None then agent.model_hosts else []))
  in
  let* () = Result.map_error (fun (`Image e | `Down e) -> e) (ensure_proxy ctx) in
  let* () = write_policy ctx in
  let net = sandbox_network name in
  remove_network ctx checked;
  let* _ =
    podman ctx
      [
        "network"; "create"; "--internal";
        "--label"; "abscind.egress-of=" ^ proxy_id ctx; "--label"; "abscind.network-of=" ^ name; net;
      ]
  in
  let* () = connect_proxy ctx net in
  let proxy_url = Printf.sprintf "http://%s:%s@%s:%d" name proxy_token proxy_alias proxy_port in
  let* proxy_args =
    List.fold_left
      (fun acc var ->
        let* args = acc in
        let* _ = podman ctx ~stdin:proxy_url [ "secret"; "create"; proxy_secret name var; "-" ] in
        Ok (args @ [ "--secret"; proxy_secret name var ^ ",type=env,target=" ^ var ]))
      (Ok []) Spec.proxy_vars
  in
  (* abscind's CA, for an agent the proxy sets the credential for. *)
  let* ca_args =
    match agent.ca_env with
    | Some var when kept <> None ->
        let copy = sandbox_ca_file ctx name in
        let* () = Ca.copy ~dir:(ca_dir ctx) copy in
        Ok [ "--volume"; copy ^ ":" ^ ca_in_sandbox ^ ":ro"; "--env"; var ^ "=" ^ ca_in_sandbox ]
    | _ -> Ok []
  in
  (* The agent's own environment, unless the spec sets the same; and the
     models to offer in its sessions (ABSCIND_MODELS, as /v1/info lists
     them now). *)
  let models_env =
    (match models_for agent with
    | Some (l, _) -> [ ("ABSCIND_MODELS", Yojson.Safe.to_string (`List (List.map Models.to_json l))) ]
    | None -> [])
    (* The spec's model ("default": the agent's own, nothing to set). *)
    @
    match (spec.model, agent.model_var) with
    | Some m, Some var when m <> "default" -> [ (var, m) ]
    | _ -> []
  in
  let agent_env = List.filter (fun (k, _) -> not (List.mem_assoc k spec.env)) (agent.env @ models_env) in
  (* 5. The container. *)
  let labels =
    [
      (label, name);
      ("abscind.key", key);
      ("abscind.agent", spec.agent);
      ("abscind.mode", match spec.mode with Http -> "http" | Relay -> "relay");
      ("abscind.spec", fingerprint);
      ("abscind.volumes-reused", string_of_bool reused);
      ("abscind.egress", sandbox_egress);
      ("abscind.egress-allow", String.concat "," allow);
    ]
    @ (match spec.max_lifetime with
      | Some s -> [ ("abscind.expires-at", Printf.sprintf "%.0f" (Unix.time () +. float_of_int s)) ]
      | None -> [])
    @ (match spec.model with Some m -> [ ("abscind.model", m) ] | None -> [])
    @ spec.labels
  in
  (* HTTP mode: the image's entrypoint, agentd's API on a port published
     on the host's loopback. Relay mode: [agentd relay], no port at all; the
     host attaches through us (GET /v1/sandboxes/ID/attach). *)
  let adapter = agent.adapter in
  let before_image, after_image =
    match spec.mode with
    | Http ->
        ( [ "--publish"; "127.0.0.1::8787" ],
          (* These replace the image's default command: the adapter, named. *)
          [ "--adapter-cmd"; adapter; "--agent-user"; "agent" ] )
    | Relay ->
        ( [ "--entrypoint"; "agentd" ],
          [
            "relay"; "--adapter"; spec.agent; "--adapter-cmd"; adapter;
            "--workspace"; "/workspace"; "--token-file"; "/run/secrets/agentd-token";
            "--agent-user"; "agent";
          ] )
  in
  (* agentd runs as the container's root with two capabilities, to start
     the agent's processes as the user agent (no capabilities), its files
     served by a helper running as agent; the agent then cannot read
     agentd's token or memory, nor reach its socket (1n637zdc). *)
  let* _ =
    podman ctx
      ([ "run"; "--detach"; "--name"; name ]
      @ List.concat_map (fun (k, v) -> [ "--label"; k ^ "=" ^ v ]) labels
      @ [
          "--init"; "--user"; "0";
          "--cap-drop=all"; "--cap-add=SETUID,SETGID";
          "--security-opt"; "no-new-privileges";
          "--memory"; spec.memory; "--pids-limit"; string_of_int spec.pids;
        ]
      @ log_args
      @ (match spec.cpus with Some c -> [ "--cpus"; Printf.sprintf "%g" c ] | None -> [])
      @ List.concat_map (fun (k, v) -> [ "--env"; k ^ "=" ^ v ]) (agent_env @ spec.env)
      @ [ "--network"; net ]
      @ before_image
      @ [
          "--secret"; token_secret name ^ ",type=mount,target=agentd-token,mode=0400,uid=0";
          "--volume"; workspace_volume name ^ ":/workspace";
          "--volume"; agent_volume name ^ ":" ^ agent.state_dir;
        ]
      @ secret_args @ proxy_args @ ca_args @ [ image ] @ after_image)
  in
  (* 6. Wait for agentd's readiness line. *)
  let rec wait n =
    match podman ctx [ "logs"; name ] with
    | Ok out when contains out "AGENTD_READY" -> Ok ()
    | _ when n = 0 -> Error "agentd did not become ready within 15s"
    | _ -> (
        match podman ctx [ "inspect"; "--format"; "{{.State.Running}}"; name ] with
        | Ok "true\n" | Ok "true" ->
            Eio.Time.sleep ctx.clock 0.2;
            wait (n - 1)
        | _ ->
            let logs = Result.value (podman ctx [ "logs"; name ]) ~default:"" in
            Error ("the container stopped:\n" ^ logs))
  in
  wait 75

type put_result =
  | Created of sandbox
  | Existing of sandbox
  | Conflict of string * sandbox option
  | Invalid of string
  | Egress_refused of string  (** egress.require: why it would not be "allowlist". *)
  | Image_refused of string  (** The image speaks another interface (agent/PROTOCOL). *)
  | Failed of string

(* PUT /v1/sandboxes/KEY: create the sandbox of KEY unless it exists. *)
let put_sandbox (ctx : _ ctx) ~key (spec : Spec.t) =
  let checked = Spec.Name.of_key key in
  let name = (checked :> string) in
  let image = Option.value spec.image ~default:ctx.image in
  let fingerprint = Spec.fingerprint spec in
  (* A credential control would keep (egress stage b) goes into a header
     the proxy writes: refused if empty, or with control characters that
     would break or split it. *)
  let agent = agent_of spec in
  let keepable var =
    ctx.injection && Agent.injectable agent
    && List.exists (fun (c : Agent.credential) -> c.var = var && c.placeholder <> None) agent.credentials
  in
  let bad_value v = v = "" || String.exists (fun c -> Char.code c < 0x20 || Char.code c = 0x7f) v in
  let missing_credential =
    List.find_map
      (fun (var, (s : Spec.secret)) ->
        let value = match s.source with Value v -> Some v | From_control -> credential var in
        match (s.source, value) with
        | _, Some v when keepable var && s.mode = Env && bad_value v ->
            Some
              (Printf.sprintf "secrets.%s: empty, or with control characters (it would go into an HTTP header)" var)
        | Value _, _ -> None
        | From_control, _ when not (List.mem var Agent.credential_vars) ->
            Some
              (Printf.sprintf "secrets.%s: only %s can come from the control plane" var
                 (String.concat " and " Agent.credential_vars))
        | From_control, Some v when v <> "" -> None
        | From_control, _ ->
            Some (var ^ " is not given to the control plane (its credentials directory or its environment)"))
      spec.secrets
  in
  with_lock ctx name @@ fun () ->
  match find_sandbox ctx name with
  | Error e -> Failed e
  | Ok (Some s) when s.key <> Some key ->
      Conflict (Printf.sprintf "sandbox %s exists for another key" name, None)
  | Ok (Some s) when s.fingerprint <> Some fingerprint ->
      Conflict ("a sandbox exists for this key with a different spec", Some s)
  | Ok (Some s) -> Existing s
  | Ok None -> (
      match (missing_credential, egress_of ctx agent spec) with
      | Some e, _ -> Invalid e
      | None, _ when spec.model <> None && agent.model_var = None ->
          Invalid (Printf.sprintf "model: the %s agent has no model to choose" agent.name)
      | None, _
        when spec.model <> None
             && (match agent.model_var with Some v -> List.mem_assoc v spec.env | None -> false) ->
          Invalid (Printf.sprintf "model and env.%s: give the model once" (Option.get agent.model_var))
      | None, Hosts (r, rs) when spec.egress_require -> Egress_refused (Egress.explain r rs)
      | None, _ when not (image_exists ctx image) ->
        Invalid (Printf.sprintf "image %s not found: build it with the pipeline (sandbox/)" image)
      | None, _ when Result.is_error (check_image ctx image) ->
          Image_refused (Result.get_error (check_image ctx image))
      | None, _ -> (
        (* Leftovers of an earlier sandbox of this key (its secrets, its
           token), except its volumes, which a recreated sandbox reuses. *)
        delete_sandbox ~keep_volumes:true ~container:false ~quiet:true ctx checked;
        Hashtbl.replace ctx.creating name ();
        let result =
          Fun.protect
            ~finally:(fun () ->
              Hashtbl.remove ctx.creating name;
              changed ctx name)
            (fun () ->
              (* An exception is a failure like the others: its cleanup
                 below then runs, and no half-made sandbox is left for the
                 next operation (see [with_lock]). *)
              match start_sandbox ctx ~name:checked ~key ~image ~fingerprint spec with
              | result -> result
              | exception (Eio.Cancel.Cancelled _ as e) -> raise e
              | exception e -> Error (Printexc.to_string e))
        in
        match result with
        | Ok () -> (
            Logs.info (fun m -> m "created %s for %S (%s)" name key spec.agent);
            match find_sandbox ctx name with
            | Ok (Some s) -> Created s
            | Ok None -> Failed "the sandbox vanished after its creation"
            | Error e -> Failed e)
        | Error e when contains e "already in use" ->
            (* Someone else created it meanwhile (another control on this
               Podman): it is not ours to clean up. *)
            Conflict (Printf.sprintf "sandbox %s was created by someone else meanwhile" name, None)
        | Error e ->
            (* Podman's error can quote what the spec put on its command line. *)
            Logs.warn (fun m -> m "creating %s failed: %s" name (Log_text.shown ~max:1000 e));
            (* Its volumes are new unless a previous sandbox left them; keep
               them, as a delete with keepVolume would have. *)
            delete_sandbox ~keep_volumes:true ctx checked;
            Failed e))

let list_images ctx =
  match podman ctx [ "images"; "--format"; "json" ] with
  | Error _ as e -> e
  | Ok out -> (
      match Yojson.Safe.from_string out with
      | `List images ->
          Ok
            (List.filter_map
               (fun i ->
                 let names =
                   match member "Names" i with
                   | Some (`List l) -> List.filter_map (function `String s -> Some s | _ -> None) l
                   | _ -> []
                 in
                 (* Not the egress proxy's: no sandbox starts from it. *)
                 let proxy =
                   match member "Labels" i with Some (`Assoc l) -> List.mem_assoc proxy_label l | _ -> false
                 in
                 let ours =
                   if proxy then [] else List.filter (String.starts_with ~prefix:"localhost/abscind-") names
                 in
                 match (ours, string_member "Digest" i) with
                 | [], _ | _, None -> None
                 | first :: _, Some digest ->
                     let repo =
                       match String.rindex_opt first ':' with
                       | Some j when not (String.contains (String.sub first j (String.length first - j)) '/') ->
                           String.sub first 0 j
                       | _ -> first
                     in
                     Some
                       (`Assoc
                         [
                           ("ref", `String (repo ^ "@" ^ digest));
                           ("names", `List (List.map (fun n -> `String n) ours));
                           ("id", `String (Option.value (string_member "Id" i) ~default:""));
                           ( "createdAt",
                             match member "Created" i with
                             | Some (`Int t) -> `String (iso8601 (float_of_int t))
                             | _ -> `Null );
                         ]))
               images)
      | `Null -> Ok []
      | _ -> Error "unexpected output from podman images"
      | exception Yojson.Json_error e -> Error e)

(* The volumes of sandboxes, kept or in use, grouped by sandbox. Volumes
   made before they were labelled do not show. *)
type volumes = {
  v_sandbox : string;
  v_key : string option;
  v_labels : (string * string) list;  (** The client's. *)
  v_names : string list;
}

let volumes_json v ~in_use =
  `Assoc
    [
      ("id", `String v.v_sandbox);
      ("key", match v.v_key with Some k -> `String k | None -> `Null);
      ("labels", `Assoc (List.map (fun (k, x) -> (k, `String x)) v.v_labels));
      ("volumes", `List (List.map (fun n -> `String n) v.v_names));
      ("inUse", `Bool in_use);
    ]

let list_volumes ctx =
  match
    podman ctx [ "volume"; "ls"; "--filter"; "label=abscind.volume-of"; "--format"; "json" ]
  with
  | Error _ as e -> e
  | Ok out -> (
      match Yojson.Safe.from_string out with
      | `List l ->
          let one v =
            let labels =
              match member "Labels" v with
              | Some (`Assoc l) ->
                  List.filter_map (function k, `String x -> Some (k, x) | _ -> None) l
              | _ -> []
            in
            match (string_member "Name" v, List.assoc_opt "abscind.volume-of" labels) with
            | Some n, Some sandbox -> Some (sandbox, n, labels)
            | _ -> None
          in
          let entries = List.filter_map one l in
          let sandboxes = List.sort_uniq compare (List.map (fun (s, _, _) -> s) entries) in
          Ok
            (List.map
               (fun sandbox ->
                 let mine = List.filter (fun (s, _, _) -> s = sandbox) entries in
                 let _, _, labels = List.hd mine in
                 {
                   v_sandbox = sandbox;
                   v_key = List.assoc_opt "abscind.key" labels;
                   v_labels =
                     List.sort compare
                       (List.filter (fun (k, _) -> not (Spec.reserved_label k)) labels);
                   v_names = List.sort compare (List.map (fun (_, n, _) -> n) mine);
                 })
               sandboxes)
      | `Null -> Ok []
      | _ -> Error "unexpected output from podman volume ls"
      | exception Yojson.Json_error e -> Error e)

(* --- Proxy to agentd ----------------------------------------------------- *)

let agentd_target ctx name =
  let ( let* ) = Result.bind in
  let* s = find_sandbox ctx name in
  let* port =
    match s with
    | Some { mode = "relay"; _ } ->
        Error (Printf.sprintf "sandbox %s is in relay mode: attach with GET /v1/sandboxes/%s/attach" name name)
    | Some { state = "running"; port = Some p; _ } -> Ok p
    | Some s -> Error (Printf.sprintf "sandbox %s is %s" name s.state)
    | None -> Error ("no sandbox " ^ name)
  in
  let* token = read_token ctx name in
  Ok (port, token)

let agentd_headers ?last_event_id token =
  Http.Header.of_list
    ([ ("authorization", "Bearer " ^ token); ("content-type", "application/json") ]
    @ match last_event_id with Some id -> [ ("last-event-id", id) ] | None -> [])

let agentd_uri port resource =
  Uri.of_string (Printf.sprintf "http://127.0.0.1:%d%s" port resource)

(* A plain request: the whole response, read at once. *)
let agentd_call ctx ~port ~token meth resource body =
  Eio.Switch.run @@ fun sw ->
  let response, response_body =
    Cohttp_eio.Client.call ctx.client ~sw ~headers:(agentd_headers token)
      ?body:(Option.map Cohttp_eio.Body.of_string body)
      meth (agentd_uri port resource)
  in
  let text = Eio.Buf_read.(of_flow ~max_size:(16 * 1024 * 1024) response_body |> take_all) in
  (Http.Response.status response, text)

(* agentd's event stream, proxied (C3): agentd is asked first, so that its
   status reaches the client, and the copy is chunked, so that a stream
   that ends ends for the client too, on a connection it can reuse.

   The call runs in a fiber of the client connection's switch, under a
   switch of its own, which holds agentd's connection and ends (closing
   it) when [release] is called or the body has been read:
   - not 200, or 200 but not an event stream: the body is read whole in
     the fiber, and its switch ends before the answer is used;
   - the stream ended (agentd's EOF or error), the event over its bound,
     the client gone or stalled: [copy_agentd_events] returns or raises,
     and its caller's [Fun.protect] calls [release];
   - the client connection's switch ending first (the response never
     started): the fiber is cancelled with it. *)
type agentd_events =
  | Plain of Http.Status.t * string * string  (** Status, content-type, body. *)
  | Events of Eio.Buf_read.t * (unit -> unit)  (** The stream, and its release. *)

(* An event's bound, from its first line to its blank line. *)
let max_agentd_event = 16 * 1024 * 1024

let agentd_events ctx ~conn_sw ~port ~token ?last_event_id resource =
  let answer, set_answer = Eio.Promise.create () in
  let released, release = Eio.Promise.create () in
  let release () = ignore (Eio.Promise.try_resolve release ()) in
  Eio.Fiber.fork ~sw:conn_sw (fun () ->
      try
        Eio.Switch.run @@ fun sw ->
        let response, body =
          Cohttp_eio.Client.call ctx.client ~sw ~headers:(agentd_headers ?last_event_id token) `GET
            (agentd_uri port resource)
        in
        let content_type =
          Option.value (Http.Header.get (Http.Response.headers response) "content-type") ~default:"application/json"
        in
        let event_stream =
          String.starts_with ~prefix:"text/event-stream" (String.lowercase_ascii (String.trim content_type))
        in
        let status = Http.Response.status response in
        if status = `OK && event_stream then (
          let reader = Eio.Buf_read.of_flow ~max_size:max_agentd_event body in
          ignore (Eio.Promise.try_resolve set_answer (Ok (Events (reader, release))));
          Eio.Promise.await released)
        else
          let text = Eio.Buf_read.(of_flow ~max_size:(16 * 1024 * 1024) body |> take_all) in
          ignore (Eio.Promise.try_resolve set_answer (Ok (Plain (status, content_type, text))))
      with
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e -> ignore (Eio.Promise.try_resolve set_answer (Error (Printexc.to_string e))));
  Eio.Promise.await answer

exception Event_too_long

(* The copy: each event, up to its blank line, as one chunk, under a
   progress deadline (Flush_deadline: a client gone or stalled raises).
   agentd's stream ending, at EOF or on an error, ends the chunks: the
   client sees a complete response and reconnects with Last-Event-ID; an
   unfinished event is dropped. An event over its bound raises
   [Event_too_long], with no terminal chunk: a cut stream is not complete. *)
let copy_agentd_events ctx ~name reader oc =
  let oc = Flush_deadline.create oc in
  let event = Buffer.create 1024 in
  let rec loop () =
    match Eio.Buf_read.line reader with
    | exception End_of_file -> ()
    | exception Eio.Buf_read.Buffer_limit_exceeded -> raise Event_too_long
    | exception (Eio.Io _ as e) ->
        Logs.info (fun m ->
            m "%s: agentd's event stream failed: %s" name (Log_text.shown ~max:500 (Printexc.to_string e)))
    | line when Buffer.length event + String.length line + 1 > max_agentd_event -> raise Event_too_long
    | line ->
        Buffer.add_string event line;
        Buffer.add_char event '\n';
        if line = "" then (
          let text = Buffer.contents event in
          Buffer.clear event;
          Flush_deadline.string oc (Printf.sprintf "%x\r\n" (String.length text));
          Flush_deadline.string oc text;
          Flush_deadline.string oc "\r\n";
          Flush_deadline.flush ~clock:ctx.clock ~idle:30.0 oc);
        loop ()
  in
  loop ();
  Flush_deadline.string oc "0\r\n\r\n";
  Flush_deadline.flush ~clock:ctx.clock ~idle:30.0 oc

(* --- Events and logs ------------------------------------------------------ *)

(* Streamed responses are chunked, so that one that ends (logs without
   follow) ends for the client too, on a connection that stays usable. *)
let streaming_response content_type =
  Http.Response.make ~status:`OK
    ~headers:
      (Http.Header.of_list
         [
           ("content-type", content_type);
           ("cache-control", "no-cache");
           ("transfer-encoding", "chunked");
         ])
    ()

let write_chunk oc s =
  if s <> "" then (
    Eio.Buf_write.string oc (Printf.sprintf "%x\r\n" (String.length s));
    Eio.Buf_write.string oc s;
    Eio.Buf_write.string oc "\r\n";
    Eio.Buf_write.flush oc)

let end_chunks oc =
  Eio.Buf_write.string oc "0\r\n\r\n";
  Eio.Buf_write.flush oc

(* GET /v1/events: Podman's container events for our sandboxes, as SSE.

   An event's id is Podman's time for it, in nanoseconds, so a stream
   resumes from Podman's own journal (podman events --since), across
   restarts of control too, without gaps as long as Podman keeps them.
   Each event carries the sandbox's record as it is when the event is
   sent, not when it happened: a replayed event never shows a state older
   than one already seen, and a client only has to apply the last record
   it got for each sandbox. A sandbox that is gone reads as "deleted".

   Every stream starts with the record of every sandbox there is (a
   snapshot, ended by a "synced" event), then follows, from the client's
   Last-Event-ID or from now: one request gives the whole state and its
   changes, and a resumed stream also gets the changes Podman has no
   event for. *)

(* The Podman statuses that change a sandbox's state; the others (exec,
   mount, cleanup, health_status…) do not. *)
let state_events = [ "create"; "start"; "died"; "pause"; "unpause"; "remove" ]

let nanos_of_time t = Printf.sprintf "%.0f" (Float.round (t *. 1e9))

(* "1795094963761764497" -> "1795094963.761764497", for --since. *)
let since_of_nanos n =
  let l = String.length n in
  if l <= 9 then "0." ^ String.make (9 - l) '0' ^ n
  else String.sub n 0 (l - 9) ^ "." ^ String.sub n (l - 9) 9

let valid_nanos s =
  s <> "" && String.length s <= 20 && String.for_all (function '0' .. '9' -> true | _ -> false) s

(* What remains of a deleted sandbox: what its event says. *)
let deleted_json ~name labels =
  let ours k = List.assoc_opt k labels in
  `Assoc
    [
      ("id", `String name);
      ("key", match ours "abscind.key" with Some k -> `String k | None -> `Null);
      ("agent", match ours "abscind.agent" with Some a -> `String a | None -> `Null);
      ( "labels",
        `Assoc
          (List.filter_map
             (fun (k, v) -> if Spec.reserved_label k then None else Some (k, `String v))
             (List.sort compare labels)) );
      ("state", `String "deleted");
      ("problems", `List []);
    ]

(* [selected key labels]: the client's filters, on its own labels. *)
let events_stream (ctx : _ ctx) ~selected ~last_event_id oc =
  (* An event as one chunk, with no lock and nothing protected (yayq552c):
     the chunk goes into [oc] whole, since [Buf_write.string] never yields
     (flush_deadline.ml), and only the flush waits, cancellably and under a
     progress deadline. Three fibers write events: [podman_events],
     [control_changes] and [keepalive], all under the [Fiber.any] at the
     end, after the snapshot and "synced", written before it starts. The
     first failure (the client gone, a stall, a cancellation) leaves that
     [Fiber.any], which cancels the other two, and the stream ends: nothing
     writes to [oc] after it, so it needs no broken flag. *)
  (* The raw writer is shadowed: everything goes through the counted one
     (Flush_deadline.t). *)
  let oc = Flush_deadline.create oc in
  let write_event text =
    if text <> "" then (
      Flush_deadline.string oc (Printf.sprintf "%x\r\n" (String.length text));
      Flush_deadline.string oc text;
      Flush_deadline.string oc "\r\n";
      Flush_deadline.flush ~clock:ctx.clock ~idle:30.0 oc)
  in
  let send ~id ~event ~time record_json =
    let data =
      `Assoc [ ("event", `String event); ("time", `String time); ("sandbox", record_json) ]
    in
    write_event (Printf.sprintf "id: %s\ndata: %s\n\n" id (Yojson.Safe.to_string data))
  in
  let now () = iso8601 (Unix.gettimeofday ()) in
  (* Digit strings: longer is larger, else compare as text. *)
  let later a b = (String.length a, a) > (String.length b, b) in
  (* Where Podman's events start: the client's resume point, or now. *)
  let resume =
    match last_event_id with Some n -> n | None -> nanos_of_time (Unix.gettimeofday ())
  in
  (* The latest Podman event seen: every id sent, so that a client never
     resumes from earlier than an event it got. *)
  let last = ref resume in
  (* Send NAME's current record, or [gone ()] if it has none. *)
  let send_current ~event ~time ~gone name =
    let record =
      match find_sandbox ctx name with
      | Ok (Some s) -> Some (s.key, s.labels, sandbox_json s)
      | Ok None -> gone ()
      | Error e ->
          Logs.warn (fun m -> m "events: %s" e);
          None
    in
    match record with
    | Some (key, labels, json) when selected key labels -> send ~id:!last ~event ~time json
    | _ -> ()
  in
  Eio.Switch.run @@ fun sw ->
  (* Control's own changes, from now on. *)
  let ours = Eio.Stream.create 1024 in
  let watcher = !(ctx.next_watcher) in
  incr ctx.next_watcher;
  (* Never blocks a PUT: for a client too slow to take 1024 changes, the
     stream ends, and reconnecting gives it a snapshot. *)
  let overflowed = ref false in
  Hashtbl.replace ctx.watchers watcher (fun event name ->
      if Eio.Stream.length ours < 1024 then Eio.Stream.add ours (event, name) else overflowed := true);
  Eio.Switch.on_release sw (fun () -> Hashtbl.remove ctx.watchers watcher);
  let r, w = Eio.Process.pipe ~sw ctx.mgr in
  let _proc =
    Eio.Process.spawn ~sw ctx.mgr ~stdout:w
      [
        "podman"; "events"; "--format"; "json"; "--filter"; "type=container"; "--filter";
        "label=" ^ label; "--since=" ^ since_of_nanos resume;
      ]
  in
  Eio.Flow.close w;
  (* Podman is now recording from [resume]: list what exists, on resuming
     too, since an [update] is not replayed. The replay that follows
     brings deletions; its records are current, so it never undoes the
     snapshot. *)
  (match list_sandboxes ctx with
  | Ok l ->
      List.iter
        (fun s ->
          if selected s.key s.labels then
            send ~id:resume ~event:"snapshot" ~time:(now ()) (sandbox_json s))
        l
  | Error e -> Logs.warn (fun m -> m "events: %s" e));
  (* The snapshot is complete: a client may drop the sandboxes it knew of
     that were not in it. *)
  write_event
    (Printf.sprintf "id: %s\ndata: %s\n\n" resume
       (Yojson.Safe.to_string (`Assoc [ ("event", `String "synced"); ("time", `String (now ())) ])));
  let reader = Eio.Buf_read.of_flow ~max_size:(1024 * 1024) r in
  let rec podman_events () =
    let line = Eio.Buf_read.line reader in
    (match Yojson.Safe.from_string line with
    | exception Yojson.Json_error _ -> ()
    | ev -> (
        let nanos =
          match member "timeNano" ev with
          | Some (`Int n) -> Some (string_of_int n)
          | Some (`Intlit n) -> Some n
          | _ -> None
        in
        match (string_member "Name" ev, string_member "Status" ev, nanos) with
        | Some name, Some status, Some nanos
          when List.mem status state_events
               (* Podman's --since is the bound; this guards it. An event
                  that comes late, earlier than one already sent, is still
                  sent (records are current), under the latest id. *)
               && later nanos resume ->
            let labels =
              match member "Attributes" ev with
              | Some (`Assoc l) ->
                  List.filter_map (function k, `String v -> Some (k, v) | _ -> None) l
              | _ -> []
            in
            let gone () =
              let client = List.filter (fun (k, _) -> not (Spec.reserved_label k)) labels in
              Some (List.assoc_opt "abscind.key" labels, client, deleted_json ~name labels)
            in
            let time =
              match member "time" ev with
              | Some (`Int t) -> iso8601 (float_of_int t)
              | _ -> now ()
            in
            if later nanos !last then last := nanos;
            send_current ~event:status ~time ~gone name
        | _ -> ()));
    podman_events ()
  in
  (* They keep the id of the last Podman event; a client resuming from it
     gets their effect in the snapshot. A sandbox that is gone is left to
     Podman's remove event. *)
  let rec control_changes () =
    let event, name = Eio.Stream.take ours in
    if !overflowed then raise End_of_file;
    send_current ~event ~time:(now ()) ~gone:(fun () -> None) name;
    control_changes ()
  in
  (* A comment now and then, so that a client (or a proxy) whose peer went
     away finds out, and so that we do. *)
  let rec keepalive () =
    Eio.Time.sleep ctx.clock 15.0;
    write_event ": keepalive\n\n";
    keepalive ()
  in
  (* Podman's end, or an overflow (End_of_file), ends the stream with its
     last chunk; the client's going (Io) or stalling (Stalled) only stops
     it, and the caller drops the connection. *)
  match Eio.Fiber.any [ podman_events; control_changes; keepalive ] with
  | () -> ()
  | exception End_of_file ->
      Flush_deadline.string oc "0\r\n\r\n";
      Flush_deadline.flush ~clock:ctx.clock ~idle:30.0 oc

(* GET /v1/sandboxes/ID/logs: podman logs, stdout and stderr together. *)
let valid_since s =
  s <> "" && String.length s <= 64 && s.[0] <> '-'
  && String.for_all (fun c -> Spec.is_alnum c || String.contains ":.+-" c) s

let logs_stream (ctx : _ ctx) ~name ~follow ~since ~tail oc =
  Eio.Switch.run @@ fun sw ->
  let r, w = Eio.Process.pipe ~sw ctx.mgr in
  let args =
    [ "podman"; "logs" ]
    @ (if follow then [ "--follow" ] else [])
    (* One argument each, so that a value can never be read as an option. *)
    @ (match since with Some s -> [ "--since=" ^ s ] | None -> [])
    @ (match tail with Some n -> [ "--tail=" ^ string_of_int n ] | None -> [])
    @ [ "--"; name ]
  in
  let _proc = Eio.Process.spawn ~sw ctx.mgr ~stdout:w ~stderr:w args in
  Eio.Flow.close w;
  let buf = Cstruct.create 4096 in
  let rec copy () =
    let n = Eio.Flow.single_read r buf in
    write_chunk oc (Cstruct.to_string (Cstruct.sub buf 0 n));
    copy ()
  in
  (* The switch's end kills podman logs, if the client left first. *)
  match copy () with
  | () -> ()
  | exception End_of_file -> (try end_chunks oc with Eio.Io _ -> ())
  | exception Eio.Io _ -> ()

(* --- HTTP server ---------------------------------------------------------- *)

let respond_json ?(status = `OK) json =
  `Response
    (Cohttp_eio.Server.respond_string ~status
       ~headers:(Http.Header.of_list [ ("content-type", "application/json") ])
       ~body:(Yojson.Safe.to_string json ^ "\n") ())

let respond_error status message = respond_json ~status (`Assoc [ ("error", `String message) ])
let no_content () = `Response (Cohttp_eio.Server.respond_string ~status:`No_content ~body:"" ())

let header request key = Http.Header.get (Http.Request.headers request) key

let host_allowed request =
  match Http_util.host_name request with
  | Some name -> List.mem name [ "127.0.0.1"; "localhost"; "::1" ]
  | None -> false

let authorized ctx request =
  match Http_util.bearer_token request with Some t -> Eqaf.equal t ctx.token | None -> false

(* Where a browser says a request comes from (S4a), for the WebSocket
   upgrade, which no CORS check covers: refused when Sec-Fetch-Site says
   another site (same-origin, or none on a GET or HEAD, is control's own)
   or the Origin isn't control's own (this request's Host, already checked
   by host_allowed: another port is another origin). Clients that send
   neither header, as non-browser ones do, are not affected. A browser
   cannot set Authorization on a WebSocket, so this is belt and braces
   since S4b. "http://" holds because control serves plain HTTP on
   loopback names only (host_allowed): a TLS front would need this
   revisited. *)
let own_origin request =
  Option.map (fun h -> "http://" ^ String.lowercase_ascii h) (header request "host")

let fetch_site request = Option.map String.lowercase_ascii (header request "sec-fetch-site")

let origin request = Option.map String.lowercase_ascii (header request "origin")

let from_elsewhere request =
  (match (fetch_site request, Http.Request.meth request) with
   | Some "same-origin", _ | Some "none", (`GET | `HEAD) -> false
   | Some _, _ -> true
   | None, _ -> false)
  || match origin request with Some o -> Some o <> own_origin request | None -> false

let json_body request = Http_util.media_type request = Some "application/json"

let bundle_body request =
  match Http_util.media_type request with
  | Some ("application/x-git-bundle" | "application/octet-stream") -> true
  | _ -> false

let read_body body = Eio.Buf_read.(of_flow ~max_size:(4 * 1024 * 1024) body |> take_all)

let query_flag uri key =
  match Uri.get_query_param uri key with Some ("1" | "true") -> true | _ -> false

(* ?label=k=v, repeated: all must match. *)
let label_filters uri =
  List.concat_map
    (fun (k, vs) ->
      if k <> "label" then []
      else
        List.map
          (fun v ->
            match String.index_opt v '=' with
            | Some i -> (String.sub v 0 i, Some (String.sub v (i + 1) (String.length v - i - 1)))
            | None -> (v, None))
          vs)
    (Uri.query uri)

let matches filters labels =
  List.for_all
    (fun (k, v) ->
      match (List.assoc_opt k labels, v) with
      | Some _, None -> true
      | Some x, Some v -> x = v
      | None, _ -> false)
    filters

(* --- Attach (relay mode) ---------------------------------------------------

   GET /v1/sandboxes/ID/attach?epoch=N[&after=SEQ][&channel=C]: a
   WebSocket to a relay-mode sandbox's agentd, one text message per frame
   in each direction (A2: hello, then {"seq", "msg"}, then exit).

   We reach agentd with [podman exec -i ID agentd attach]: a process in the
   container that connects to agentd's socket there (which never leaves
   the container) and copies it to its stdin/stdout, which Podman carries
   to us, also through podman machine's VM. agent/apps/agentd says why this
   rather than a mounted socket or agentd's own stdio. agentd's answer to
   the first line is read before the upgrade, so that its refusals (409 for
   a stale epoch) are HTTP statuses. *)

let attach_line ~token ~epoch ~after ~channel =
  Yojson.Safe.to_string
    (`Assoc
      [
        ( "attach",
          `Assoc
            ([ ("token", `String token); ("epoch", `Int epoch) ]
            @ (match after with Some a -> [ ("after", `Int a) ] | None -> [])
            @ match channel with Some c -> [ ("channel", `String c) ] | None -> []) );
      ])
  ^ "\n"

(* Starts the exec and reads agentd's first line: the hello, or a refusal
   (status, message). *)
let open_attach (ctx : _ ctx) ~sw ~name ~token ~epoch ~after ~channel =
  let in_r, in_w = Eio.Process.pipe ~sw ctx.mgr in
  let out_r, out_w = Eio.Process.pipe ~sw ctx.mgr in
  let err = Buffer.create 256 in
  let proc =
    Eio.Process.spawn ~sw ctx.mgr ~stdin:in_r ~stdout:out_w ~stderr:(Eio.Flow.buffer_sink err)
      [ "podman"; "exec"; "-i"; name; "agentd"; "attach" ]
  in
  Eio.Flow.close in_r;
  Eio.Flow.close out_w;
  let reader = Eio.Buf_read.of_flow ~max_size:(64 * 1024 * 1024) out_r in
  let kill () = try Eio.Process.signal proc Sys.sigkill with Eio.Cancel.Cancelled _ as e -> raise e | _ -> () in
  let first =
    try
      Eio.Flow.copy_string (attach_line ~token ~epoch ~after ~channel) in_w;
      Eio.Time.with_timeout_exn ctx.clock 15.0 (fun () -> Ok (Eio.Buf_read.line reader))
    with
    | Eio.Time.Timeout -> Error (`Gateway_timeout, "agentd did not answer")
    | End_of_file | Eio.Io _ ->
        Error (`Bad_gateway, "agentd attach failed: " ^ String.trim (Buffer.contents err))
  in
  match first with
  | Error e ->
      kill ();
      Error e
  | Ok line -> (
      match Yojson.Safe.from_string line with
      | `Assoc (("hello", _) :: _) -> Ok (line, reader, in_w, kill)
      | `Assoc [ ("error", e) ] ->
          kill ();
          let status = match member "status" e with Some (`Int n) -> n | _ -> 502 in
          let message = Option.value (string_member "message" e) ~default:"refused" in
          Error (Http.Status.of_int status, message)
      | _ | (exception Yojson.Json_error _) ->
          kill ();
          Error (`Bad_gateway, "agentd answered: " ^ line))

(* Frames both ways until either side ends. *)
let pump_attach ~ws ~reader ~to_agentd ~hello =
  let from_agentd () =
    Websocket.send_text ws hello;
    (try
       while true do
         Websocket.send_text ws (Eio.Buf_read.line reader)
       done
     with End_of_file | Eio.Io _ -> ());
    (* The channel ended (the agent exited, after its exit frame), or
       another attach took over. *)
    Websocket.close ws ~code:1000 ~reason:"channel closed"
  in
  let from_host () =
    let rec loop () =
      match Websocket.receive ws with
      | Ok (Websocket.Text t) when not (String.contains t '\n') ->
          Eio.Flow.copy_string (t ^ "\n") to_agentd;
          loop ()
      | Ok (Websocket.Text _) -> Websocket.close ws ~code:1003 ~reason:"one frame per message, no newline"
      | Ok (Websocket.Binary _) -> Websocket.close ws ~code:1003 ~reason:"text messages only"
      | Error _ -> ()
    in
    loop ()
  in
  try Eio.Fiber.first from_agentd from_host
  with Websocket.Closed | Websocket.Write_stalled | Eio.Io _ | End_of_file -> ()

let attach_route (ctx : _ ctx) ~conn_sw request uri name =
  let int_param k =
    match Uri.get_query_param uri k with
    | None -> Ok None
    | Some v -> (
        match int_of_string_opt v with Some n when n >= 0 -> Ok (Some n) | _ -> Error k)
  in
  let channel = Uri.get_query_param uri "channel" in
  match (int_param "epoch", int_param "after") with
  | Error k, _ | _, Error k -> respond_error `Bad_request ("invalid " ^ k)
  | Ok None, _ -> respond_error `Bad_request "epoch is required"
  | _ when (match channel with Some c -> not (Spec.valid_key c) | None -> false) ->
      respond_error `Bad_request "invalid channel"
  | Ok (Some epoch), Ok after -> (
      let refuse status message sandbox =
        respond_json ~status
          (`Assoc [ ("error", `String message); ("sandbox", match sandbox with Some s -> sandbox_json s | None -> `Null) ])
      in
      match find_sandbox ctx name with
      | Error e -> respond_error `Internal_server_error e
      | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
      | Ok (Some s) when s.mode <> "relay" -> refuse `Conflict "the sandbox is not in relay mode" (Some s)
      | Ok (Some s) when s.suspended <> None ->
          respond_json ~status:`Conflict
            (`Assoc
              [
                ("error", `String ("the sandbox is suspended (" ^ Option.get s.suspended ^ "): resume it first"));
                ("reason", `String "suspended"); ("sandbox", sandbox_json s);
              ])
      | Ok (Some s) when s.state <> "running" -> refuse `Conflict ("the sandbox is " ^ s.state) (Some s)
      | Ok (Some s) when not (Websocket.is_upgrade request) ->
          refuse `Upgrade_required "attach is a WebSocket" (Some s)
      | Ok (Some s) -> (
          match Websocket.handshake request with
          | Error (status, message) ->
              `Response
                (Cohttp_eio.Server.respond_string ~status
                   ~headers:(Http.Header.of_list (Websocket.refusal_headers status))
                   ~body:message ())
          | Ok upgrade -> (
              match read_token ctx name with
              | Error e -> respond_error `Internal_server_error e
              | Ok token -> (
                  match open_attach ctx ~sw:conn_sw ~name ~token ~epoch ~after ~channel with
                  | Error (status, message) -> refuse status message (Some s)
                  | Ok (hello, reader, to_agentd, kill) ->
                      `Expert
                        ( upgrade,
                          fun ic oc ->
                            let ws = Websocket.create ~clock:ctx.clock Websocket.Server ic oc in
                            Fun.protect ~finally:kill (fun () ->
                                pump_attach ~ws ~reader ~to_agentd ~hello);
                            raise Websocket.Connection_done )))))

(* --- Export (A3) ---------------------------------------------------------------

   GET /v1/sandboxes/ID/export?ref=R[&base=B][&commitDirty=tracked|all&message=M][&force=1]:
   a git bundle of R (of B..R with a base), made in the sandbox by git, as
   the agent's user; the client checks it and pushes it with its own
   credential, which never enters the sandbox. With commitDirty, what is
   not committed is committed first (tracked: git add -u, the tracked
   files' changes only; all, or 1: git add -A, untracked files included; a
   commit only if something is staged), hooks disabled. Refused with 409 during a turn
   (agentd's status), or with commitDirty when HEAD is not on R.
   force=1 skips agentd's status, on purpose both when it says a turn is in
   progress and when it cannot be read (no 502 then): so that the work can
   leave a sandbox whose turn never ends. With commitDirty, the commit then
   runs beside an agent that may be writing files or running git (see the
   README); without it, only what is committed is bundled. *)

(* Git names we pass on: a conservative set, never an option, no "..". *)
let valid_git_name s =
  s <> "" && String.length s <= 200 && s.[0] <> '-' && s.[0] <> '/'
  && String.for_all (fun c -> Spec.is_alnum c || String.contains "._/-" c) s
  && not (contains s "..")
  && not (String.ends_with ~suffix:"/" s || String.ends_with ~suffix:".lock" s)

let workspace = "/workspace"

(* [git ARGS] in the sandbox, as its user, in the workspace. *)
let sandbox_git ctx ?stdin name args =
  podman ctx ?stdin ([ "exec"; "-i"; "--user"; "agent"; "--workdir"; workspace; name; "git" ] @ args)

(* agentd's status (relay mode): whether a turn is in progress. *)
let turn_in_progress (ctx : _ ctx) name =
  match read_token ctx name with
  | Error e -> Error e
  | Ok token -> (
      let line = Yojson.Safe.to_string (`Assoc [ ("status", `Assoc [ ("token", `String token) ]) ]) ^ "\n" in
      match podman ctx ~stdin:line [ "exec"; "-i"; name; "agentd"; "attach" ] with
      | Error e -> Error ("agentd's status: " ^ e)
      | Ok out -> (
          match Yojson.Safe.from_string (String.trim out) with
          | json -> (
              match Option.bind (member "status" json) (member "turnInProgress") with
              | Some (`Bool b) -> Ok b
              | _ -> Error ("agentd's status: " ^ String.trim out))
          | exception Yojson.Json_error _ -> Error ("agentd's status: " ^ String.trim out)))

type commit_dirty = No_commit | Tracked | All

(* --- Transfers (rypn4hjq) ----------------------------------------------------

   Export and import carry a bundle between a client and a sandbox. What
   the client paces (its upload, its download) is done on control's side,
   with a file in STATE/transfer, outside the sandbox's lock, so that a slow
   client never holds off a delete or a suspend. What runs in the sandbox
   (git, the copies in and out) is done under the lock, by one deadline
   (--transfer-deadline, 120 s by default) kept on control's side: that is
   what guarantees the lock's release, also when the container is frozen
   or a podman exec never returns. In the container, each command also
   runs under [timeout -s KILL] for the time left, a courtesy that stops
   the process there (git, not what git started: a filter's children may
   go on).

   One transfer per sandbox at a time (409 transfer_in_progress), so that
   control's disk holds at most one bundle per sandbox, bounded by
   --max-import or --max-export.

   A client that stalls is dropped after --transfer-idle seconds (30 by
   default), its slot freed: so a stopped client never holds one. The two
   sides differ. An upload's bound is a true idle bound: any bytes read
   reset it. A download is sent in chunks of {!export_chunk} bytes, each
   flushed under Flush_deadline, whose progress is what the connection's
   socket takes; the kernel may take a chunk only once it has room for
   most of it, so the bound is in effect a minimum rate: one chunk per
   --transfer-idle seconds, about 550 bytes/s at 30 s. *)

let transfer_dir ctx = Filename.concat ctx.state_dir "transfer"

(* A download's chunk: small, so that --transfer-idle's minimum rate is far
   below any real link's. *)
let export_chunk = 16384
let transfer_file ctx kind = Filename.concat (transfer_dir ctx) (Printf.sprintf "%s-%s" kind (random_hex 8))

(* For [timeout] in the container: the whole seconds left, at least 1. *)
let seconds_left ctx ~deadline = string_of_int (max 1 (int_of_float (Float.ceil (deadline -. Eio.Time.now ctx.clock))))

(* A command in the sandbox, as its user, in the workspace, by [deadline]. *)
let in_sandbox_by ctx ~deadline ?stdin name args =
  by ctx ~deadline (fun () ->
      Result.map_error
        (fun e -> `Failed e)
        (podman ctx ?stdin
           ([ "exec"; "-i"; "--user"; "agent"; "--workdir"; workspace; name; "timeout"; "-s"; "KILL"; seconds_left ctx ~deadline ]
           @ args)))

(* git in the sandbox, by [deadline]. core.fsmonitor off: a first defence
   against the agent's repository running a command of its own, not the
   fix (a clean filter is another way in, which the deadline bounds). *)
let git_by ctx ~deadline ?stdin name args = in_sandbox_by ctx ~deadline ?stdin name ("git" :: "-c" :: "core.fsmonitor=false" :: args)

(* A transfer's file in the sandbox, removed with its own short bound,
   also when the request is being cancelled (a client gone): protected, so
   that the cancellation does not leave it behind. *)
let remove_in_sandbox ctx name path =
  Eio.Cancel.protect (fun () ->
      ignore (in_sandbox_by ctx ~deadline:(Eio.Time.now ctx.clock +. 10.0) name [ "rm"; "-f"; path ]))

(* The sandbox's file [src] into control's new file [dst] (0600), by
   [deadline], at most [limit] bytes, counted here as they arrive: the
   sandbox cannot make it more. *)
let copy_out ctx ~deadline ~limit name src dst =
  by ctx ~deadline (fun () ->
      Eio.Switch.run @@ fun sw ->
      let r, w = Eio.Process.pipe ~sw ctx.mgr in
      let p =
        Eio.Process.spawn ~sw ctx.mgr ~stdout:w
          [ "podman"; "exec"; "--user"; "agent"; name; "timeout"; "-s"; "KILL"; seconds_left ctx ~deadline; "cat"; src ]
      in
      Eio.Flow.close w;
      match Unix.openfile dst [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL; Unix.O_CLOEXEC ] 0o600 with
      | exception (Unix.Unix_error _ as e) -> Error (`Failed (Files.message e))
      | fd -> (
          Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
          let buf = Cstruct.create 65536 in
          let rec loop total =
            match Eio.Flow.single_read r buf with
            | n when total + n > limit -> Error `Too_large
            | n ->
                Files.write_all fd (Cstruct.to_string ~len:n buf) 0;
                loop (total + n)
            | exception End_of_file -> (
                match Eio.Process.await p with
                | `Exited 0 -> Ok ()
                | `Exited c -> Error (`Failed (Printf.sprintf "copying the bundle out: exit %d" c))
                | `Signaled n -> Error (`Failed (Printf.sprintf "copying the bundle out: signal %d" n)))
          in
          try loop 0 with Unix.Unix_error _ as e -> Error (`Failed (Files.message e))))

(* Control's file [src] into the sandbox's new file [dst], by [deadline]. *)
let copy_in ctx ~deadline name src dst =
  by ctx ~deadline (fun () ->
      Eio.Path.with_open_in Eio.Path.(ctx.fs / src) @@ fun source ->
      Eio.Switch.run @@ fun sw ->
      let err = Buffer.create 256 in
      let p =
        Eio.Process.spawn ~sw ctx.mgr ~stdin:source ~stderr:(Eio.Flow.buffer_sink err)
          [
            "podman"; "exec"; "-i"; "--user"; "agent"; name; "timeout"; "-s"; "KILL"; seconds_left ctx ~deadline;
            "sh"; "-c"; "cat > " ^ Filename.quote dst;
          ]
      in
      match Eio.Process.await p with
      | `Exited 0 -> Ok ()
      | _ -> Error (`Failed ("copying the bundle in: " ^ String.trim (Buffer.contents err))))

(* A client's upload into control's new file [dst] (0600), at most [limit]
   bytes; an hour at most, and never --transfer-idle seconds without a
   byte. Outside any lock. *)
let receive ctx ~limit body dst =
  match Unix.openfile dst [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL; Unix.O_CLOEXEC ] 0o600 with
  | exception (Unix.Unix_error _ as e) -> Error (`Failed (Files.message e))
  | fd -> (
      Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
      let buf = Cstruct.create 65536 in
      let rec loop total =
        match Eio.Time.with_timeout ctx.clock ctx.transfer_idle (fun () -> Ok (Eio.Flow.single_read body buf)) with
        | Error `Timeout -> Error `Upload_stalled
        | Ok n when total + n > limit -> Error `Too_large
        | Ok n ->
            Files.write_all fd (Cstruct.to_string ~len:n buf) 0;
            loop (total + n)
        | exception End_of_file -> Ok ()
      in
      match Eio.Time.with_timeout_exn ctx.clock 3600.0 (fun () -> loop 0) with
      | r -> r
      | exception Eio.Time.Timeout -> Error `Upload_timeout
      | exception ((Eio.Io _ | Unix.Unix_error _) as e) -> Error (`Failed (Printexc.to_string e)))

(* A transfer's failure, for the client: a status, a reason, a message, and
   the record for a 409. *)
type transfer_error = { status : Http.Status.t; reason : string option; message : string; sandbox : sandbox option }

let fail_transfer ?reason ?sandbox status message = Error { status; reason; message; sandbox }

(* The answer to a failed transfer, for every route: the error, its reason
   and the sandbox's record when there is one. *)
let respond_transfer_error e =
  respond_json ~status:e.status
    (`Assoc
      ([ ("error", `String e.message) ]
      @ (match e.reason with Some r -> [ ("reason", `String r) ] | None -> [])
      @ match e.sandbox with Some s -> [ ("sandbox", sandbox_json s) ] | None -> []))

(* --- Whether the agent is busy (pt6w50dr) -----------------------------------

   GET /v1/sandboxes/ID/busy: [busy] and [activity], read live from agentd's
   status answer: its turn, its running ACP terminals, and its foreign
   processes (agent/libs/busy). One read, under one bound, no lock. *)

type activity = {
  turn : bool;
  relay : (string * Yojson.Safe.t list * int) option;
      (** The channel, the unanswered prompts' ids and the last seq, of one
          moment (wsc4z3wx); all or none: an image from before does not say. *)
  terminals : int;
  processes : int;
}

(* Exited: nothing runs. Unknown: cannot tell (paused, http mode,
   creating, deleting, or a read that failed, timed out or did not
   settle), never "no turn". *)
type busy_read = Busy_exited | Busy_unknown | Busy_known of activity

let busy_bound = 5.0

let read_busy (ctx : _ ctx) (s : sandbox) =
  if s.state = "exited" then Busy_exited
  else if s.state <> "running" || s.mode <> "relay" then Busy_unknown
  else
    match read_token ctx s.name with
    | Error _ -> Busy_unknown
    | Ok token -> (
        let line = Yojson.Safe.to_string (`Assoc [ ("status", `Assoc [ ("token", `String token) ]) ]) ^ "\n" in
        let deadline = Eio.Time.now ctx.clock +. busy_bound in
        let read () =
          Result.map_error
            (fun e -> `Failed e)
            (podman ctx ~stdin:line
               [ "exec"; "-i"; s.name; "timeout"; "-s"; "KILL"; Printf.sprintf "%.0f" busy_bound; "agentd"; "attach" ])
        in
        let unknown why =
          Logs.info (fun m -> m "%s: busy: cannot tell (%s)" s.name (Log_text.shown ~max:300 why));
          Busy_unknown
        in
        match by ctx ~deadline read with
        | Error `Timeout -> unknown (Printf.sprintf "no answer within %g s" busy_bound)
        | Error (`Failed e) -> unknown e
        | Ok out -> (
            match member "status" (Yojson.Safe.from_string (String.trim out)) with
            | exception Yojson.Json_error _ -> unknown ("agentd's answer: " ^ out)
            | None -> unknown ("agentd's answer: " ^ out)
            | Some st -> (
                match (member "turnInProgress" st, member "terminals" st, member "settled" st, member "processes" st) with
                | Some (`Bool turn), Some (`Int terminals), Some (`Bool true), Some (`Int processes) ->
                    let relay =
                      match (member "channel" st, member "prompts" st, member "lastSeq" st) with
                      | Some (`String channel), Some (`List prompts), Some (`Int last_seq) -> Some (channel, prompts, last_seq)
                      | _ -> None
                    in
                    Busy_known { turn; relay; terminals; processes }
                | _, _, Some (`Bool false), _ -> unknown "agentd's scan of /proc did not settle"
                | _ -> unknown ("agentd's answer (an image from before busy?): " ^ out))))

(* The record's two fields, from one read: [busy] is true exactly when a
   part is, so the two cannot disagree. *)
let busy_fields = function
  | Busy_exited -> [ ("busy", `Bool false); ("activity", `Null) ]
  | Busy_unknown -> [ ("busy", `Null); ("activity", `Null) ]
  | Busy_known a ->
      let channel, prompts, last_seq =
        match a.relay with
        | Some (channel, prompts, last_seq) -> (`String channel, `List prompts, `Int last_seq)
        | None -> (`Null, `Null, `Null)
      in
      [
        ("busy", `Bool (a.turn || a.terminals > 0 || a.processes > 0));
        ( "activity",
          `Assoc
            [
              ("turnInProgress", `Bool a.turn); ("prompts", prompts); ("channel", channel); ("lastSeq", last_seq);
              ("terminals", `Int a.terminals); ("processes", `Int a.processes);
            ] );
      ]

let sandbox_timeout ctx =
  fail_transfer ~reason:"sandbox_timeout" `Gateway_timeout
    (Printf.sprintf "the sandbox's commands did not finish within %g s" ctx.transfer_deadline)

(* --- Suspend and resume (A5) ------------------------------------------------

   POST /v1/sandboxes/ID/suspend?mode=stop|pause[&force=1] sets a sandbox
   aside: stop (the default) stops its container, volumes kept, memory
   freed, surviving restarts; pause freezes it (podman pause), memory and
   processes kept, resumed with no reload. Refused during a turn unless
   forced. POST …/resume starts or unpauses it: the same container, on
   its image. Both idempotent; the record's [suspended] says how it was
   set aside (written before, so Podman's event already carries it). *)

let suspended_file ctx name = Filename.concat (sandbox_dir ctx name) "suspended"

(* agentd's readiness line, printed after [since] (epoch seconds). *)
let wait_ready (ctx : _ ctx) name ~since =
  let rec wait n =
    (* Whole seconds: every Podman reads them; the old run's line is older. *)
    match podman ctx [ "logs"; "--since"; Printf.sprintf "%.0f" (Float.of_int (truncate since)); name ] with
    | Ok out when contains out "AGENTD_READY" -> Ok ()
    | _ when n = 0 -> Error "agentd did not become ready within 15s"
    | _ -> (
        match podman ctx [ "inspect"; "--format"; "{{.State.Running}}"; name ] with
        | Ok "true\n" | Ok "true" ->
            Eio.Time.sleep ctx.clock 0.2;
            wait (n - 1)
        | _ -> Error "the container stopped")
  in
  wait 75

let suspend_route (ctx : _ ctx) uri name =
  let mode = Option.value (Uri.get_query_param uri "mode") ~default:"stop" in
  let force = query_flag uri "force" in
  let conflict ~reason message s =
    respond_json ~status:`Conflict
      (`Assoc [ ("error", `String message); ("reason", `String reason); ("sandbox", sandbox_json s) ])
  in
  if mode <> "stop" && mode <> "pause" then respond_error `Bad_request "mode: stop or pause"
  else
    with_lock ctx name @@ fun () ->
    match find_sandbox ctx name with
    | Error e -> respond_error `Internal_server_error e
    | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
    (* Already so: the same answer (a client may repeat itself). *)
    | Ok (Some s) when s.suspended = Some mode && s.state = (if mode = "stop" then "exited" else "paused") ->
        respond_json (sandbox_json s)
    | Ok (Some s) when mode = "pause" && s.state <> "running" ->
        conflict ~reason:"not_running" ("only a running sandbox can be paused; it is " ^ s.state) s
    | Ok (Some s) when not (List.mem s.state [ "running"; "paused"; "exited" ]) ->
        conflict ~reason:"not_running" ("the sandbox is " ^ s.state) s
    | Ok (Some s) -> (
        let busy =
          if force || s.state <> "running" || s.mode <> "relay" then Ok false else turn_in_progress ctx name
        in
        match busy with
        | Error e -> respond_error `Bad_gateway e
        | Ok true -> conflict ~reason:"turn_in_progress" "a turn is in progress (force=1 to suspend anyway)" s
        | Ok false -> (
            match write_private (suspended_file ctx name) mode with
            | Error e -> respond_error `Internal_server_error ("suspend: " ^ e)
            | Ok () ->
            let result =
              match (mode, s.state) with
              (* Paused outside control: already so. *)
              | "pause", "paused" -> Ok ""
              | "pause", _ -> podman ctx [ "pause"; name ]
              | _, "exited" -> Ok ""
              (* Stopping a frozen container: thawed first. *)
              | _, "paused" -> Result.bind (podman ctx [ "unpause"; name ]) (fun _ -> podman ctx [ "stop"; "--time"; "10"; name ])
              | _ -> podman ctx [ "stop"; "--time"; "10"; name ]
            in
            match result with
            | Error e ->
                (try Sys.remove (suspended_file ctx name) with Sys_error _ -> ());
                respond_error `Internal_server_error e
            | Ok _ -> (
                Logs.info (fun m -> m "%s: suspended (%s)" name mode);
                changed ctx name;
                match find_sandbox ctx name with
                | Ok (Some s) -> respond_json (sandbox_json s)
                | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
                | Error e -> respond_error `Internal_server_error e)))

let resume_route (ctx : _ ctx) name =
  with_lock ctx name @@ fun () ->
  let current () =
    match find_sandbox ctx name with
    | Ok (Some s) -> respond_json (sandbox_json s)
    | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
    | Error e -> respond_error `Internal_server_error e
  in
  match find_sandbox ctx name with
  | Error e -> respond_error `Internal_server_error e
  | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
  (* Running and not set aside: nothing to do. *)
  | Ok (Some s) when s.state = "running" && s.suspended = None -> respond_json (sandbox_json s)
  | Ok (Some s) when not (List.mem s.state [ "running"; "paused"; "exited" ]) ->
      respond_json ~status:`Conflict
        (`Assoc
          [
            ("error", `String ("the sandbox is " ^ s.state)); ("reason", `String "not_running");
            ("sandbox", sandbox_json s);
          ])
  | Ok (Some s) -> (
      (* Cleared first: the events of the start already show it running. *)
      (try Sys.remove (suspended_file ctx name) with Sys_error _ -> ());
      let since = Unix.gettimeofday () in
      let check_ca () =
        Option.iter
          (fun present -> ignore (check_sandbox_ca ctx ~present ~state:"running" name))
          (Ca.read (Ca.cert_file (ca_dir ctx)))
      in
      let result =
        match s.state with
        | "paused" -> Result.map ignore (podman ctx [ "unpause"; name ])
        | "exited" ->
            (* The present CA, if it uses it: the start mounts the copy
               again. One that cannot be written leaves the old one, and
               "ca-replaced" if it is another CA's. Checked before the start,
               whose events already show the record without the problem: a
               client acts on it. *)
            let copy = sandbox_ca_file ctx name in
            if Sys.file_exists copy then
              Result.iter_error (fun e -> Logs.warn (fun m -> m "%s: %s" name e)) (Ca.copy ~dir:(ca_dir ctx) copy);
            check_ca ();
            Result.bind (podman ctx [ "start"; name ]) (fun _ -> wait_ready ctx name ~since)
        | _ -> Ok ()
      in
      match result with
      | Error e ->
          (* Still set aside, not crashed: the client may retry. *)
          Option.iter
            (fun mode ->
              Result.iter_error
                (fun e -> Logs.warn (fun m -> m "%s: the suspension not kept: %s" name e))
                (write_private (suspended_file ctx name) mode))
            s.suspended;
          changed ctx name;
          respond_error `Internal_server_error ("resume: " ^ e)
      | Ok () ->
          Logs.info (fun m -> m "%s: resumed" name);
          (* Again, for a CA replaced meanwhile. *)
          check_ca ();
          changed ctx name;
          current ())

(* Export's half in the sandbox, under its lock and by one deadline: the
   sandbox is the one the request found (its container), still running;
   the turn check; commitDirty's commit; the bundle; its copy out to
   [local], bounded. The bundle in the sandbox is removed, under the lock,
   with its own short bound. *)
let export_in_sandbox ctx ~s0 ~r ~base ~commit_dirty ~message ~force ~local =
  let deadline = Eio.Time.now ctx.clock +. ctx.transfer_deadline in
  let name = s0.name in
  let ( let* ) = Result.bind in
  let git ?stdin args = git_by ctx ~deadline ?stdin name args in
  let failed = function
    | `Timeout -> sandbox_timeout ctx
    | `Failed e -> fail_transfer ~reason:"git" `Internal_server_error e
  in
  match find_sandbox ctx name with
  | Error e -> fail_transfer `Internal_server_error e
  | Ok None -> fail_transfer `Not_found ("no sandbox " ^ name)
  (* Made again for the same key meanwhile: not the sandbox asked for. *)
  | Ok (Some s) when s.container_id <> s0.container_id -> fail_transfer `Not_found ("no sandbox " ^ name)
  | Ok (Some s) when s.state <> "running" ->
      fail_transfer ~reason:"not_running" ~sandbox:s `Conflict ("the sandbox is " ^ s.state)
  | Ok (Some s) -> (
      (* With force, agentd is not asked: neither a turn that never ends
         nor an agentd that cannot answer (the 502) keeps the work in. *)
      let busy =
        if force || s.mode <> "relay" then Ok false
        else by ctx ~deadline (fun () -> Result.map_error (fun e -> `Agentd e) (turn_in_progress ctx name))
      in
      match busy with
      | Error `Timeout -> sandbox_timeout ctx
      | Error (`Agentd e) -> fail_transfer `Bad_gateway e
      | Ok true ->
          fail_transfer ~reason:"turn_in_progress" ~sandbox:s `Conflict "a turn is in progress (force=1 to export anyway)"
      | Ok false -> (
          let committed =
            match commit_dirty with
            | None | Some No_commit -> Ok ()
            | Some ((Tracked | All) as mode) -> (
                let* head =
                  match git [ "symbolic-ref"; "--quiet"; "--short"; "HEAD" ] with
                  | Ok h -> Ok (String.trim h)
                  | Error `Timeout -> sandbox_timeout ctx
                  | Error (`Failed _) -> fail_transfer ~reason:"not_on_ref" ~sandbox:s `Conflict "HEAD is not on a branch"
                in
                if head <> r then
                  fail_transfer ~reason:"not_on_ref" ~sandbox:s `Conflict (Printf.sprintf "HEAD is on %s, not %s" head r)
                else
                  let* () =
                    match git [ "add"; (if mode = Tracked then "-u" else "-A") ] with Ok _ -> Ok () | Error e -> failed e
                  in
                  match git [ "diff"; "--cached"; "--quiet" ] with
                  | Ok _ -> Ok () (* nothing staged *)
                  | Error `Timeout -> sandbox_timeout ctx
                  | Error (`Failed _) -> (
                      match
                        git ~stdin:message
                          [ "-c"; "core.hooksPath=/dev/null"; "-c"; "commit.gpgsign=false"; "commit"; "--no-verify"; "--file=-" ]
                      with
                      | Ok _ -> Ok ()
                      | Error e -> failed e))
          in
          let* () = committed in
          let bundle = Printf.sprintf "/tmp/abscind-export-%s.bundle" (random_hex 8) in
          (* The bundle in the sandbox: this function's, removed here. *)
          Fun.protect ~finally:(fun () -> remove_in_sandbox ctx name bundle) @@ fun () ->
          let range = match base with Some b -> b ^ ".." ^ r | None -> r in
          let* () =
            match git [ "bundle"; "create"; bundle; range ] with
            | Ok _ -> Ok ()
            | Error `Timeout -> sandbox_timeout ctx
            | Error (`Failed e) when contains e "empty bundle" ->
                fail_transfer ~reason:"nothing_to_export" ~sandbox:s `Conflict ("nothing to export: " ^ range)
            | Error (`Failed e) -> fail_transfer ~reason:"git" `Bad_request ("git bundle: " ^ e)
          in
          match copy_out ctx ~deadline ~limit:ctx.max_export name bundle local with
          | Ok () -> Ok ()
          | Error `Timeout -> sandbox_timeout ctx
          | Error `Too_large ->
              fail_transfer ~reason:"too_large" `Request_entity_too_large
                (Printf.sprintf "the bundle is larger than %d bytes" ctx.max_export)
          | Error (`Failed e) -> fail_transfer ~reason:"git" `Internal_server_error e))

let export_route (ctx : _ ctx) ~conn_sw uri name =
  let ref_ = Uri.get_query_param uri "ref" and base = Uri.get_query_param uri "base" in
  let commit_dirty =
    match Uri.get_query_param uri "commitDirty" with
    | None | Some ("0" | "false") -> Some No_commit
    | Some "tracked" -> Some Tracked
    | Some ("all" | "1" | "true") -> Some All
    | Some _ -> None
  in
  let message = Option.value (Uri.get_query_param uri "message") ~default:"Work in progress" in
  let force = query_flag uri "force" in
  (* Each 409 says why, for the client to react: retry later, switch
     branch, or report that there is nothing new. *)
  let conflict ~reason message sandbox =
    respond_json ~status:`Conflict
      (`Assoc
        [
          ("error", `String message);
          ("reason", `String reason);
          ("sandbox", match sandbox with Some s -> sandbox_json s | None -> `Null);
        ])
  in
  match (ref_, base) with
  | _ when commit_dirty = None -> respond_error `Bad_request "commitDirty: tracked or all"
  | None, _ -> respond_error `Bad_request "ref is required"
  | Some r, _ when not (valid_git_name r) -> respond_error `Bad_request "invalid ref"
  | _, Some b when not (valid_git_name b) -> respond_error `Bad_request "invalid base"
  (* Any text, several lines included (git reads it on stdin), but no NUL. *)
  | _ when String.contains message '\000' || String.length message > 16384 ->
      respond_error `Bad_request "invalid message"
  | Some r, base -> (
      match find_sandbox ctx name with
      | Error e -> respond_error `Internal_server_error e
      | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
      | Ok (Some s) when s.state <> "running" ->
          conflict ~reason:"not_running" ("the sandbox is " ^ s.state) (Some s)
      | Ok (Some s) when Hashtbl.mem ctx.transfers name ->
          conflict ~reason:"transfer_in_progress" "an export or import of this sandbox is under way" (Some s)
      | Ok (Some s0) -> (
          (* The transfer: its slot and control's copy of the bundle. Its
             owner is the response, which releases it when it ends; or this
             function, when there is nothing to stream; or, if the response
             never starts, the client connection's end. Once only. *)
          Hashtbl.replace ctx.transfers name ();
          let local = transfer_file ctx "export" in
          let released = ref false and hook = ref Eio.Switch.null_hook in
          let release () =
            if not !released then (
              released := true;
              Eio.Switch.remove_hook !hook;
              (try Sys.remove local with Sys_error _ -> ());
              Hashtbl.remove ctx.transfers name)
          in
          hook := Eio.Switch.on_release_cancellable conn_sw release;
          let made =
            match with_lock ctx name (fun () -> export_in_sandbox ctx ~s0 ~r ~base ~commit_dirty ~message ~force ~local) with
            | made -> made
            | exception e ->
                release ();
                raise e
          in
          match made with
          | Error e ->
              release ();
              respond_transfer_error e
          | Ok () ->
              (* From control's copy: the sandbox is not touched again. *)
              `Expert
                ( streaming_response "application/x-git-bundle",
                  fun _ic oc ->
                    Fun.protect ~finally:release @@ fun () ->
                    let fd = Unix.openfile local [ Unix.O_RDONLY; Unix.O_CLOEXEC ] 0 in
                    Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
                    let oc = Flush_deadline.create oc in
                    let send text =
                      Flush_deadline.string oc text;
                      Flush_deadline.flush ~clock:ctx.clock ~idle:ctx.transfer_idle oc
                    in
                    let buf = Bytes.create export_chunk in
                    let rec copy () =
                      match Unix.read fd buf 0 export_chunk with
                      | 0 -> send "0\r\n\r\n"
                      | n ->
                          send (Printf.sprintf "%x\r\n%s\r\n" n (Bytes.sub_string buf 0 n));
                          copy ()
                    in
                    (* A client gone or stalled: the connection is dropped,
                       with no terminal chunk, so that a cut bundle is not
                       a complete response; the slot is freed. *)
                    try copy () with
                    | Flush_deadline.Stalled ->
                        Logs.info (fun m ->
                            m "%s: an export's client took no chunk for %g s: dropped" name ctx.transfer_idle);
                        raise Websocket.Connection_done
                    | Eio.Io _ -> raise Websocket.Connection_done )))

(* --- Import (A3) ---------------------------------------------------------------

   PUT /v1/sandboxes/ID/import?branch=B[&start=S], a git bundle in the body
   (made by the client from its own mirror, with its own credential): code
   in, at any time. It only updates upstream refs (refs/remotes/upstream/*,
   from the bundle's branches), never the working tree or the agent's
   branches, so it is idempotent and safe on kept volumes. Only the first
   import into an empty workspace creates the repository and checks out S
   (default B) from upstream/B. *)

(* Import's half in the sandbox, under its lock and by one deadline: the
   sandbox is the one the request found (its container), still running;
   the bundle copied in from [local]; steps 2 to 4. The bundle in the
   sandbox is removed, under the lock, with its own short bound. *)
let import_in_sandbox ctx ~s0 ~branch:b ~start ~local =
  let deadline = Eio.Time.now ctx.clock +. ctx.transfer_deadline in
  let name = s0.name in
  let ( let* ) = Result.bind in
  let git args = git_by ctx ~deadline name args in
  match find_sandbox ctx name with
  | Error e -> fail_transfer `Internal_server_error e
  | Ok None -> fail_transfer `Not_found ("no sandbox " ^ name)
  | Ok (Some s) when s.container_id <> s0.container_id -> fail_transfer `Not_found ("no sandbox " ^ name)
  | Ok (Some s) when s.state <> "running" -> fail_transfer ~reason:"not_running" `Conflict ("the sandbox is " ^ s.state)
  | Ok (Some _) ->
      let bundle = Printf.sprintf "/tmp/abscind-import-%s.bundle" (random_hex 8) in
      (* The bundle in the sandbox: this function's, removed here. *)
      Fun.protect ~finally:(fun () -> remove_in_sandbox ctx name bundle) @@ fun () ->
      let* () =
        match copy_in ctx ~deadline name local bundle with
        | Ok () -> Ok ()
        | Error `Timeout -> sandbox_timeout ctx
        | Error (`Failed e) -> fail_transfer ~reason:"receive" `Internal_server_error e
      in
      let* has_repo, fresh =
        match (git [ "rev-parse"; "--git-dir" ], git [ "rev-parse"; "--verify"; "--quiet"; "HEAD" ]) with
        | Error `Timeout, _ | _, Error `Timeout -> sandbox_timeout ctx
        | repo, head -> Ok (Result.is_ok repo, Result.is_error head)
      in
      (* 2. The repository, if there is none yet, only in an empty
         workspace. "First import" means nothing checked out yet, so that a
         first import that failed halfway can be retried. *)
      let* () =
        if not fresh then Ok ()
        else
          match in_sandbox_by ctx ~deadline name [ "sh"; "-c"; "[ -z \"$(ls -A | grep -v '^\\.git$')\" ]" ] with
          | Error `Timeout -> sandbox_timeout ctx
          | Error (`Failed _) ->
              fail_transfer ~reason:"workspace_not_empty" `Conflict "the workspace has files but nothing checked out"
          | Ok _ when has_repo -> Ok ()
          | Ok _ -> (
              match git [ "init"; "--quiet"; "--initial-branch"; start ] with
              | Ok _ -> Ok ()
              | Error `Timeout -> sandbox_timeout ctx
              | Error (`Failed e) -> fail_transfer ~reason:"git" `Internal_server_error ("git init: " ^ e))
      in
      (* 3. The bundle's branches, as upstream refs only. *)
      let* () =
        match git [ "bundle"; "verify"; "--quiet"; bundle ] with
        | Error `Timeout -> sandbox_timeout ctx
        | Error (`Failed e) -> fail_transfer ~reason:"bad_bundle" `Bad_request ("git bundle verify: " ^ String.trim e)
        | Ok _ -> (
            match git [ "fetch"; "--quiet"; "--no-tags"; bundle; "+refs/heads/*:refs/remotes/upstream/*" ] with
            | Ok _ -> Ok ()
            | Error `Timeout -> sandbox_timeout ctx
            | Error (`Failed e) -> fail_transfer ~reason:"bad_bundle" `Bad_request ("git fetch: " ^ String.trim e))
      in
      (* 4. The first import starts a branch. *)
      let* () =
        if not fresh then Ok ()
        else
          match git [ "rev-parse"; "--verify"; "--quiet"; "refs/remotes/upstream/" ^ b ] with
          | Error `Timeout -> sandbox_timeout ctx
          | Error (`Failed _) -> fail_transfer ~reason:"no_such_branch" `Bad_request ("the bundle has no branch " ^ b)
          | Ok _ -> (
              match git [ "checkout"; "--quiet"; "-B"; start; "refs/remotes/upstream/" ^ b ] with
              | Ok _ -> Ok ()
              | Error `Timeout -> sandbox_timeout ctx
              | Error (`Failed e) -> fail_transfer ~reason:"git" `Internal_server_error ("git checkout: " ^ e))
      in
      let refs =
        match git [ "for-each-ref"; "--format=%(refname:lstrip=3) %(objectname)"; "refs/remotes/upstream/" ] with
        | Ok out ->
            String.split_on_char '\n' out
            |> List.filter_map (fun l ->
                   match String.split_on_char ' ' (String.trim l) with [ r; sha ] -> Some (r, `String sha) | _ -> None)
        | Error _ -> []
      in
      let head =
        match git [ "symbolic-ref"; "--quiet"; "--short"; "HEAD" ] with Ok h -> `String (String.trim h) | Error _ -> `Null
      in
      Ok (`Assoc [ ("created", `Bool fresh); ("head", head); ("upstream", `Assoc refs) ])

let import_route (ctx : _ ctx) uri name body =
  let branch = Uri.get_query_param uri "branch" and start = Uri.get_query_param uri "start" in
  let conflict ~reason message =
    respond_json ~status:`Conflict (`Assoc [ ("error", `String message); ("reason", `String reason) ])
  in
  match (branch, start) with
  | None, _ -> respond_error `Bad_request "branch is required"
  | Some b, _ when not (valid_git_name b) -> respond_error `Bad_request "invalid branch"
  | _, Some s when not (valid_git_name s) -> respond_error `Bad_request "invalid start"
  | Some b, start -> (
      let start = Option.value start ~default:b in
      match find_sandbox ctx name with
      | Error e -> respond_error `Internal_server_error e
      | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
      | Ok (Some s) when s.state <> "running" -> conflict ~reason:"not_running" ("the sandbox is " ^ s.state)
      | Ok (Some _) when Hashtbl.mem ctx.transfers name ->
          conflict ~reason:"transfer_in_progress" "an export or import of this sandbox is under way"
      | Ok (Some s0) -> (
          (* The transfer: its slot and control's copy of the upload, this
             function's, released by its [finally] on every path. *)
          Hashtbl.replace ctx.transfers name ();
          let local = transfer_file ctx "import" in
          Fun.protect
            ~finally:(fun () ->
              (try Sys.remove local with Sys_error _ -> ());
              Hashtbl.remove ctx.transfers name)
          @@ fun () ->
          let answer = function Ok json -> respond_json json | Error e -> respond_transfer_error e in
          (* An upload cut short, its body unread: once answered, the
             connection is dropped, or cohttp would read the rest of the
             body as the next request. The answer is written after this
             function's [finally] (cohttp writes it once the route has
             returned), so the slot is free first; to a client not
             reading it may not be taken, so it is bounded too. *)
          let and_drop (`Response write) =
            `Response
              (fun arg ->
                ignore (Eio.Time.with_timeout ctx.clock ctx.transfer_idle (fun () -> Ok (write arg)));
                raise Websocket.Connection_done)
          in
          (* 1. The upload, on control's side, without the lock. *)
          match receive ctx ~limit:ctx.max_import body local with
          | Error `Too_large ->
              answer
                (fail_transfer ~reason:"too_large" `Request_entity_too_large
                   (Printf.sprintf "the bundle is larger than %d bytes" ctx.max_import))
          | Error `Upload_stalled ->
              Logs.info (fun m -> m "%s: an import's client sent nothing for %g s: dropped" name ctx.transfer_idle);
              and_drop
                (answer
                   (fail_transfer ~reason:"receive" `Request_timeout
                      (Printf.sprintf "the upload sent nothing for %g s" ctx.transfer_idle)))
          | Error `Upload_timeout ->
              and_drop (answer (fail_transfer ~reason:"receive" `Request_timeout "the upload took over an hour"))
          | Error (`Failed e) -> answer (fail_transfer ~reason:"receive" `Internal_server_error e)
          | Ok () -> answer (with_lock ctx name (fun () -> import_in_sandbox ctx ~s0 ~branch:b ~start ~local))))

(* DELETE /v1/sandboxes/ID/upstream?branch=X (repeatable): forget upstream
   refs, e.g. merged branches; imports never delete any. *)
let prune_route (ctx : _ ctx) uri name =
  let branches = List.concat_map (fun (k, vs) -> if k = "branch" then vs else []) (Uri.query uri) in
  match branches with
  | [] -> respond_error `Bad_request "branch is required (repeatable)"
  | _ when not (List.for_all valid_git_name branches) -> respond_error `Bad_request "invalid branch"
  | _ -> (
      (* Under the lock, as it writes refs an import may be fetching, and by
         the transfers' deadline: the repository is the agent's, and a hook
         (reference-transaction) may never return. *)
      with_lock ctx name @@ fun () ->
      match find_sandbox ctx name with
      | Error e -> respond_error `Internal_server_error e
      | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
      | Ok (Some s) when s.state <> "running" ->
          respond_json ~status:`Conflict
            (`Assoc [ ("error", `String ("the sandbox is " ^ s.state)); ("reason", `String "not_running") ])
      | Ok (Some _) -> (
          let deadline = Eio.Time.now ctx.clock +. ctx.transfer_deadline in
          (* Deleting a ref that is not there is fine. *)
          let timed_out =
            List.exists
              (fun b -> git_by ctx ~deadline name [ "update-ref"; "-d"; "refs/remotes/upstream/" ^ b ] = Error `Timeout)
              branches
          in
          match (timed_out, sandbox_timeout ctx) with true, Error e -> respond_transfer_error e | _ -> no_content ()))

(* At most this many untracked paths in GET …/git. *)
let max_untracked = 200

(* A path as JSON text: git's bytes when they are UTF-8, else with each
   invalid byte replaced by U+FFFD. *)
let utf_8_or_replaced s =
  if String.is_valid_utf_8 s then s
  else
    let b = Buffer.create (String.length s) in
    let rec go i =
      if i < String.length s then (
        let d = String.get_utf_8_uchar s i in
        Buffer.add_utf_8_uchar b (if Uchar.utf_decode_is_valid d then Uchar.utf_decode_uchar d else Uchar.rep);
        go (i + Uchar.utf_decode_length d))
    in
    go 0;
    Buffer.contents b

(* GET /v1/sandboxes/ID/git: the repository's state, for the client (before
   an export) and for showing a workstream: [dirty], [modified] (tracked
   files changed, staged or not), [untracked] (files neither tracked nor
   ignored, which [commitDirty=tracked] leaves out; at most
   {!max_untracked}, [untrackedTruncated] beyond). *)
let git_route (ctx : _ ctx) name =
  match find_sandbox ctx name with
  | Error e -> respond_error `Internal_server_error e
  | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
  | Ok (Some s) when s.state <> "running" ->
      respond_json ~status:`Conflict
        (`Assoc [ ("error", `String ("the sandbox is " ^ s.state)); ("reason", `String "not_running") ])
  | Ok (Some _) -> (
      match sandbox_git ctx name [ "rev-parse"; "--git-dir" ] with
      | Error _ -> respond_json (`Assoc [ ("repository", `Bool false) ])
      | Ok _ ->
          let refs prefix =
            match sandbox_git ctx name [ "for-each-ref"; "--format=%(refname) %(objectname)"; prefix ] with
            | Ok out ->
                String.split_on_char '\n' out
                |> List.filter_map (fun l ->
                       match String.split_on_char ' ' (String.trim l) with
                       | [ r; sha ] when String.starts_with ~prefix r ->
                           Some (String.sub r (String.length prefix) (String.length r - String.length prefix), `String sha)
                       | _ -> None)
            | Error _ -> []
          in
          let head =
            match sandbox_git ctx name [ "symbolic-ref"; "--quiet"; "--short"; "HEAD" ] with
            | Ok h -> `String (String.trim h)
            | Error _ -> `Null
          in
          (* Porcelain v2, NUL-separated: "1 "/"2 "/"u " entries are tracked
             files' changes (a "2 " one is followed by its original path),
             "? " ones untracked files, each listed (not their directory);
             ignored files are not listed. *)
          let status =
            match sandbox_git ctx name [ "status"; "--porcelain=v2"; "-z"; "--untracked-files=all" ] with
            | Ok out ->
                let rec go m u = function
                  | [] -> Some (m, List.rev u)
                  | e :: rest when String.starts_with ~prefix:"2 " e ->
                      go (m + 1) u (match rest with _ :: r -> r | [] -> [])
                  | e :: rest when String.starts_with ~prefix:"1 " e || String.starts_with ~prefix:"u " e ->
                      go (m + 1) u rest
                  | e :: rest when String.starts_with ~prefix:"? " e ->
                      (* One past the cap is enough to say it was reached. *)
                      let u = if List.compare_length_with u max_untracked > 0 then u else String.sub e 2 (String.length e - 2) :: u in
                      go m u rest
                  | _ :: rest -> go m u rest
                in
                go 0 [] (List.filter (( <> ) "") (String.split_on_char '\000' out))
            | Error _ -> None
          in
          let dirty, modified_json, untracked_json, truncated =
            match status with
            | Some (m, u) ->
                let shown = List.filteri (fun i _ -> i < max_untracked) u in
                ( `Bool (m > 0 || u <> []),
                  `Int m,
                  `List (List.map (fun p -> `String (utf_8_or_replaced p)) shown),
                  `Bool (List.compare_length_with u max_untracked > 0) )
            | None -> (`Null, `Null, `Null, `Null)
          in
          respond_json
            (`Assoc
              [
                ("repository", `Bool true);
                ("head", head);
                ("dirty", dirty);
                ("modified", modified_json);
                ("untracked", untracked_json);
                ("untrackedTruncated", truncated);
                ("branches", `Assoc (refs "refs/heads/"));
                ("upstream", `Assoc (refs "refs/remotes/upstream/"));
              ]))

let api (ctx : _ ctx) ~conn_sw request body uri segments =
  let meth = Http.Request.meth request in
  match (meth, segments) with
  | `GET, [ "info" ] ->
      respond_json
        (`Assoc
          [
            ("egress", `String egress);
            ("image", `String ctx.image);
            ("imageExists", `Bool (image_exists ctx ctx.image));
            ("protocol", `String Protocol.number);
            ( "imageProtocol",
              match image_protocol ctx ctx.image with Some n -> `String n | None -> `Null );
            ( "proxy",
              `Assoc
                [
                  ("image", `String ctx.proxy_image);
                  ("imageExists", `Bool (image_exists ctx ctx.proxy_image));
                  ("protocol", `String Protocol.proxy_number);
                  ("imageProtocol", match proxy_image_protocol ctx with Some n -> `String n | None -> `Null);
                ] );
            ( "credentials",
              `List
                (List.filter_map
                   (fun v ->
                     match credential v with
                     | Some x when x <> "" -> Some (`String v)
                     | _ -> None)
                   Agent.credential_vars) );
            ("agents", agents_json ());
            ("logs", `Assoc [ ("driver", `String log_driver); ("maxSize", `String log_max_size) ]);
          ])
  | `GET, [ "images" ] -> (
      match list_images ctx with
      | Ok l -> respond_json (`Assoc [ ("images", `List l) ])
      | Error e -> respond_error `Internal_server_error e)
  | `GET, [ "sandboxes" ] -> (
      let filters = label_filters uri and key = Uri.get_query_param uri "key" in
      let selected s = matches filters s.labels && (key = None || s.key = key) in
      match list_sandboxes ctx with
      | Ok l ->
          respond_json
            (`Assoc [ ("sandboxes", `List (List.map sandbox_json (List.filter selected l))) ])
      | Error e -> respond_error `Internal_server_error e)
  | `GET, [ "volumes" ] -> (
      let filters = label_filters uri and key = Uri.get_query_param uri "key" in
      match (list_volumes ctx, list_sandboxes ctx) with
      | Ok vs, Ok sandboxes ->
          let in_use v = List.exists (fun s -> s.name = v.v_sandbox) sandboxes in
          let selected v = matches filters v.v_labels && (key = None || v.v_key = key) in
          respond_json
            (`Assoc
              [
                ( "volumes",
                  `List
                    (List.map
                       (fun v -> volumes_json v ~in_use:(in_use v))
                       (List.filter selected vs)) );
              ])
      | Error e, _ | _, Error e -> respond_error `Internal_server_error e)
  | `PUT, [ "sandboxes"; key ] -> (
      if not (Spec.valid_key key) then respond_error `Bad_request "invalid key"
      else
        match Yojson.Safe.from_string (read_body body) with
        | exception Yojson.Json_error e -> respond_error `Bad_request ("invalid JSON: " ^ e)
        | json -> (
            match Spec.of_json json with
            | Error e -> respond_error `Bad_request e
            | Ok spec -> (
                match put_sandbox ctx ~key spec with
                | Created s -> respond_json ~status:`Created (sandbox_json s)
                | Existing s -> respond_json (sandbox_json s)
                | Conflict (e, s) ->
                    respond_json ~status:`Conflict
                      (`Assoc
                        [
                          ("error", `String e);
                          ("sandbox", match s with Some s -> sandbox_json s | None -> `Null);
                        ])
                | Invalid e -> respond_error `Bad_request e
                | Image_refused why ->
                    respond_json ~status:`Bad_request
                      (`Assoc [ ("error", `String why); ("reason", `String "image_incompatible") ])
                | Egress_refused why ->
                    respond_json ~status:`Bad_request
                      (`Assoc
                        [
                          ("error", `String ("egress.require: not \"allowlist\": " ^ why));
                          ("reason", `String "egress_not_allowlist");
                          ("why", `String why);
                        ])
                | Failed e -> respond_error `Internal_server_error e)))
  | `GET, [ "sandboxes"; name ] -> (
      match if valid_name name then find_sandbox ctx name else Ok None with
      | Ok (Some s) -> respond_json (sandbox_json s)
      | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
      | Error e -> respond_error `Internal_server_error e)
  (* Opt-in, apart from the record: each read is a podman exec, up to
     busy_bound on a hung container. *)
  | `GET, [ "sandboxes"; name; "busy" ] when valid_name name -> (
      match find_sandbox ctx name with
      | Ok (Some s) -> respond_json (`Assoc (busy_fields (read_busy ctx s)))
      | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
      | Error e -> respond_error `Internal_server_error e)
  | `GET, [ "events" ] -> (
      let filters = label_filters uri and key = Uri.get_query_param uri "key" in
      let selected k labels = matches filters labels && (key = None || k = key) in
      match header request "last-event-id" with
      | Some id when not (valid_nanos id) -> respond_error `Bad_request "invalid Last-Event-ID"
      | last_event_id ->
          `Expert
            ( streaming_response "text/event-stream",
              fun _ic oc ->
                (* A client gone, or taking nothing for 30 s, ends the
                   stream, whenever it happens (the snapshot included),
                   and the connection is dropped: the stream has no end,
                   and its unsent chunks are dropped with it. *)
                try events_stream ctx ~selected ~last_event_id oc
                with Eio.Io _ | Flush_deadline.Stalled -> raise Websocket.Connection_done ))
  | `GET, [ "sandboxes"; name; "logs" ] -> (
      let since = Uri.get_query_param uri "since" in
      let tail =
        match Uri.get_query_param uri "tail" with
        | None -> Ok None
        | Some t -> (
            match int_of_string_opt t with Some n when n >= 0 -> Ok (Some n) | _ -> Error ())
      in
      match (since, tail) with
      | Some s, _ when not (valid_since s) -> respond_error `Bad_request "invalid since"
      | _, Error () -> respond_error `Bad_request "invalid tail"
      | _, Ok tail -> (
          match if valid_name name then find_sandbox ctx name else Ok None with
          | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
          | Error e -> respond_error `Internal_server_error e
          | Ok (Some _) ->
              let follow = query_flag uri "follow" in
              `Expert
                ( streaming_response "text/plain; charset=utf-8",
                  fun _ic oc ->
                    logs_stream ctx ~name ~follow ~since ~tail oc )))
  | `GET, [ "sandboxes"; name; "export" ] when valid_name name -> export_route ctx ~conn_sw uri name
  | `POST, [ "sandboxes"; name; "suspend" ] when valid_name name -> suspend_route ctx uri name
  | `POST, [ "sandboxes"; name; "resume" ] when valid_name name -> resume_route ctx name
  | `PUT, [ "sandboxes"; name; "import" ] when valid_name name -> import_route ctx uri name body
  | `DELETE, [ "sandboxes"; name; "upstream" ] when valid_name name -> prune_route ctx uri name
  | `GET, [ "sandboxes"; name; "git" ] when valid_name name -> git_route ctx name
  | `GET, [ "sandboxes"; name; "attach" ] when valid_name name ->
      attach_route ctx ~conn_sw request uri name
  | `DELETE, [ "sandboxes"; name ] -> (
      (* Idempotent: deleting what is already gone succeeds. A name control
         never gives out is not a sandbox's (S10): 404. *)
      match Spec.Name.of_string name with
      | None -> respond_error `Not_found "no such sandbox"
      | Some checked ->
          with_lock ctx name (fun () -> delete_sandbox ~keep_volumes:(query_flag uri "keepVolume") ctx checked);
          no_content ())
  (* /v1/sandboxes/NAME/agentd/REST -> agentd's /REST. *)
  | _, "sandboxes" :: name :: "agentd" :: rest when valid_name name -> (
      match agentd_target ctx name with
      | Error e -> respond_error `Bad_gateway e
      | Ok (port, token) -> (
          let path = "/" ^ String.concat "/" (List.map Uri.pct_encode rest) in
          let query = match Uri.verbatim_query uri with Some q -> "?" ^ q | None -> "" in
          let target = path ^ query in
          match (meth, List.rev rest) with
          | `GET, "events" :: _ -> (
              let last_event_id = header request "last-event-id" in
              match agentd_events ctx ~conn_sw ~port ~token ?last_event_id target with
              | Error e -> respond_error `Bad_gateway e
              | Ok (Plain (status, content_type, text)) ->
                  `Response
                    (Cohttp_eio.Server.respond_string ~status
                       ~headers:(Http.Header.of_list [ ("content-type", content_type) ])
                       ~body:text ())
              | Ok (Events (reader, release)) ->
                  `Expert
                    ( streaming_response "text/event-stream",
                      fun _ic oc ->
                        Fun.protect ~finally:release @@ fun () ->
                        (* A client gone or stalled, or an event over its
                           bound: the connection is dropped. *)
                        try copy_agentd_events ctx ~name reader oc with
                        | Eio.Io _ | Flush_deadline.Stalled -> raise Websocket.Connection_done
                        | Event_too_long ->
                            Logs.warn (fun m ->
                                m "%s: an event of agentd's over %d bytes: its stream dropped" name max_agentd_event);
                            raise Websocket.Connection_done ))
          | (`GET | `POST | `DELETE), _ -> (
              let body = match meth with `POST -> Some (read_body body) | _ -> None in
              match agentd_call ctx ~port ~token meth target body with
              | status, text ->
                  `Response
                    (Cohttp_eio.Server.respond_string ~status
                       ~headers:(Http.Header.of_list [ ("content-type", "application/json") ])
                       ~body:text ())
              | exception (Eio.Io _ as e) -> respond_error `Bad_gateway (Printexc.to_string e))
          | _ -> respond_error `Method_not_allowed "method not allowed"))
  | _ -> respond_error `Not_found "no such route"

(* The page's policy: its own inline script and style only, by hash, so
   that no injected script runs beside the token it holds; requests to
   control only; never framed. *)
let page_csp =
  (* At startup: a page without its script or style fails here. *)
  let between o c =
    let find sub from =
      let n = String.length sub in
      let rec go i =
        if i + n > String.length Page.html then failwith ("the page has no " ^ sub)
        else if String.sub Page.html i n = sub then i
        else go (i + 1)
      in
      go from
    in
    let i = find o 0 + String.length o in
    String.sub Page.html i (find c i - i)
  in
  let hash s = "'sha256-" ^ Base64.encode_exn Digestif.SHA256.(to_raw_string (digest_string s)) ^ "'" in
  Printf.sprintf
    "default-src 'none'; script-src %s; style-src %s; connect-src 'self'; base-uri 'none'; \
      form-action 'none'; frame-ancestors 'none'"
    (hash (between "<script>" "</script>"))
    (hash (between "<style>" "</style>"))

let handle (ctx : _ ctx) ~conn_sw request body =
  let uri = Uri.of_string (Http.Request.resource request) in
  (* Split the encoded path, then decode each segment: a key may hold "/"
     (sent as %2F). *)
  let segments =
    String.split_on_char '/' (Uri.path uri)
    |> List.filter (( <> ) "")
    |> List.map Uri.pct_decode
  in
  let meth = Http.Request.meth request in
  if not (host_allowed request) then respond_error `Forbidden "Host not allowed"
  else
    match (meth, segments) with
    (* The page: static, no secret in it, served to anyone who names an
       allowed Host. It takes the token from its URL's fragment, which
       never reaches a server, and sends it as Authorization (S4b). *)
    | `GET, [] ->
        `Response
          (Cohttp_eio.Server.respond_string ~status:`OK
             ~headers:
               (Http.Header.of_list
                  [
                    ("content-type", "text/html; charset=utf-8");
                    ("cache-control", "no-store");
                    ("content-security-policy", page_csp);
                    (* Framed by another page, it could be clicked through. *)
                    ("x-frame-options", "DENY");
                    ("referrer-policy", "no-referrer");
                    (* The cookie earlier versions set: the token, gone. *)
                    ("set-cookie", "abscind_control=; Max-Age=0; Path=/; HttpOnly; SameSite=Strict");
                  ])
             ~body:Page.html ())
    | _ when not (authorized ctx request) ->
        respond_error `Unauthorized
          "missing or wrong token: send Authorization: Bearer TOKEN, or open the URL \
           control printed at startup"
    | _ when Websocket.is_upgrade request && from_elsewhere request ->
        respond_error `Forbidden "a WebSocket from another origin"
    (* An import's body is a git bundle; every other body is JSON. *)
    | `PUT, [ "v1"; "sandboxes"; _; "import" ] when not (bundle_body request) ->
        respond_error `Unsupported_media_type "an import's body is a git bundle (application/x-git-bundle)"
    | `PUT, [ "v1"; "sandboxes"; _; "import" ] -> api ctx ~conn_sw request body uri (List.tl segments)
    | (`POST | `PUT), _ when not (json_body request) ->
        respond_error `Unsupported_media_type "bodies must be application/json"
    | _, "v1" :: rest -> api ctx ~conn_sw request body uri rest
    | _ -> respond_error `Not_found "no such route"

(* The control plane's token: kept in the state directory (or the given
   file), created on first use. *)
let load_token ~state_dir token_file =
  let path = Option.value token_file ~default:(Filename.concat state_dir "token") in
  match In_channel.with_open_bin path In_channel.input_all with
  | t when String.length (String.trim t) >= 16 -> String.trim t
  | _ -> failwith (path ^ ": the token must have at least 16 characters")
  | exception Sys_error _ when token_file = None ->
      let t = random_hex 24 in
      (match write_private path t with Ok () -> () | Error e -> failwith (path ^ ": " ^ e));
      t

(* The token as a curl header, beside it in the state directory:
   "authorization: Bearer TOKEN" and a newline, private. Clients pass it as
   [curl -H @FILE], so that the token is on no command line, where other
   local users could read it (B5). Rewritten at each start, from the token
   in use. *)
let header_file state_dir = Filename.concat state_dir "token-header"

let write_header_file ~state_dir token =
  match write_private (header_file state_dir) ("authorization: Bearer " ^ token ^ "\n") with
  | Ok () -> ()
  | Error e -> failwith (header_file state_dir ^ ": " ^ e)

let run port socket_path state_dir image proxy_image token_file max_import max_export transfer_deadline transfer_idle injection =
  Logs.set_reporter (Log_text.reporter ());
  Logs.set_level (Some Logs.Info);
  load_credentials ();
  List.iter
    (fun src ->
      if String.starts_with ~prefix:"cohttp" (Logs.Src.name src) then
        Logs.Src.set_level src (Some Logs.Warning))
    (Logs.Src.list ());
  mkdir_p state_dir 0o700;
  let state_dir = Unix.realpath state_dir in
  (* One control per state directory: two would race on the same
     sandboxes (see [with_lock]). The lock lasts as long as the process. *)
  let lock_fd =
    Unix.openfile (Filename.concat state_dir "lock") [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_CLOEXEC ] 0o600
  in
  (try Unix.lockf lock_fd Unix.F_TLOCK 0
   with Unix.Unix_error ((Unix.EAGAIN | Unix.EACCES), _, _) ->
     Printf.eprintf "control: another control is running with state directory %s\n" state_dir;
     exit 1);
  (* What a crash in Files.write left, now that no other control writes
     here: in the state directory, the egress directory, the CA's and each
     sandbox's. *)
  Files.remove_temporaries state_dir;
  Files.remove_temporaries (Filename.concat state_dir "egress");
  Files.remove_temporaries (Filename.concat state_dir "egress/ca");
  Array.iter
    (fun name ->
      let dir = Filename.concat state_dir name in
      if valid_name name && Sys.is_directory dir then Files.remove_temporaries dir)
    (Sys.readdir state_dir);
  (* Transfers' files (rypn4hjq): each has an owner that removes it; what
     is there at startup was left by a crash. *)
  let transfers = Filename.concat state_dir "transfer" in
  mkdir_p transfers 0o700;
  Array.iter (fun f -> try Sys.remove (Filename.concat transfers f) with Sys_error _ -> ()) (Sys.readdir transfers);
  let token = load_token ~state_dir token_file in
  write_header_file ~state_dir token;
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let ctx =
    {
      mgr = Eio.Stdenv.process_mgr env;
      clock = Eio.Stdenv.clock env;
      client = Cohttp_eio.Client.make ~https:None (Eio.Stdenv.net env);
      state_dir;
      image;
      proxy_image;
      token;
      max_import;
      max_export;
      transfer_deadline;
      transfer_idle;
      transfers = Hashtbl.create 4;
      fs = (Eio.Stdenv.fs env :> Eio.Fs.dir_ty Eio.Path.t);
      injection;
      locks = Locks.create ();
      creating = Hashtbl.create 16;
      watchers = Hashtbl.create 16;
      next_watcher = ref 0;
    }
  in
  (* abscind's CA, made if it is missing, stale or for other hosts: at
     start, then checked with the proxy every minute (a control that runs
     for months renews it). Remade, it is no longer the one running sandboxes
     trust: check_ca says so, on their records at each pass, and once in the
     log, with their names. *)
  let ca_made = ref false in
  let ensure_ca () =
    try
      mkdir_p (egress_dir ctx) 0o700;
      Unix.chmod (egress_dir ctx) 0o700;
      match Ca.ensure ~dir:(ca_dir ctx) ~hosts:Agent.ca_hosts with
      | Ok `Created ->
          ca_made := true;
          Logs.info (fun m -> m "egress: abscind's CA made in %s" (ca_dir ctx))
      | Ok `Kept -> ()
      | Error e -> Logs.err (fun m -> m "egress: %s" e)
    with Unix.Unix_error _ | Sys_error _ as e -> Logs.err (fun m -> m "egress: the CA: %s" (Printexc.to_string e))
  in
  let check_ca () =
    match check_sandboxes_ca ctx with
    (* Said again at the next pass, the names still owed. *)
    | Error e -> Logs.warn (fun m -> m "egress: which sandboxes trust abscind's CA is not known: %s" e)
    | Ok affected ->
        if !ca_made then
          if affected = [] then Logs.info (fun m -> m "egress: no running sandbox trusts an earlier CA of abscind's")
          else
            Logs.warn (fun m ->
                m
                  "egress: abscind's CA was replaced, and %d sandbox(es) trust the earlier one: their model API calls \
                   fail until each is suspended with mode=stop and resumed: %s"
                  (List.length affected) (String.concat ", " affected));
        ca_made := false
  in
  ensure_ca ();
  Logs.info (fun m -> m "containers' logs: %s, at most %s each" log_driver log_max_size);
  old_log_drivers ctx;
  (* The egress proxy, started now and checked every minute, its policy
     rewritten (this machine's addresses change); while it is down, every
     sandbox behind it has a "proxy-down" problem, and while it runs but
     cannot resolve names, a "proxy-dns" one. Refused hosts are forgotten an
     hour after their last refusal. *)
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let clear kind =
        Hashtbl.to_seq_keys problems |> List.of_seq
        |> List.iter (fun name -> clear_problems ctx name (fun p -> p.kind = kind))
      in
      (* On every sandbox behind the proxy, listed now. *)
      let raise_all ~kind ?detail message =
        match list_sandboxes ctx with
        | Ok l ->
            List.iter
              (fun s ->
                if s.sandbox_egress <> "open" && s.state <> "deleting" then
                  raise_problem ctx s.name ~kind ~key:kind ?detail message)
              l
        | Error e -> Logs.warn (fun m -> m "egress proxy: %s" e)
      in
      let dns = ref Proxy_dns.initial and no_lookup = ref None in
      let check_dns () =
        let lookup = proxy_lookup ctx in
        let state, action = Proxy_dns.step !dns lookup in
        dns := state;
        (* Logged when it appears or changes, not at each pass. *)
        (match lookup with
        | Unknown e ->
            if !no_lookup <> Some e then
              Logs.warn (fun m -> m "egress proxy: whether it resolves names is not known: %s" (Log_text.shown ~max:300 e));
            no_lookup := Some e
        | Resolves | Fails -> no_lookup := None);
        match action with
        | Nothing -> ()
        | Clear { reported } ->
            if reported then Logs.info (fun m -> m "egress proxy: it resolves %s again" proxy_dns_host);
            clear "proxy-dns"
        | Report { first } ->
            if first then Logs.err (fun m -> m "egress proxy: it cannot resolve %s" proxy_dns_host);
            raise_all ~kind:"proxy-dns"
              ~detail:[ ("host", `String proxy_dns_host) ]
              (Printf.sprintf
                 "abscind's egress proxy runs but cannot resolve names (it looked up %s): this sandbox can \
                  probably reach no host, the model API included. Either this machine is offline, or Podman's \
                  DNS does not work. Control looks again every minute; check control's log if it lasts."
                 proxy_dns_host)
      in
      let rec loop () =
        ensure_ca ();
        (* Before the proxy, and whatever it does. *)
        check_ca ();
        let running () =
          Result.iter_error (fun e -> Logs.warn (fun m -> m "%s" e)) (write_policy ctx);
          clear "proxy-down";
          check_dns ()
        in
        (match ensure_proxy ctx with
        | Ok () -> running ()
        (* The sandboxes have the proxy that runs, and only new ones fail,
           with this error. *)
        | Error (`Image e) when proxy_running ctx ->
            Logs.err (fun m -> m "egress proxy: the one that runs is kept, and no sandbox can be created: %s" e);
            running ()
        | Error (`Image e | `Down e) ->
            Logs.err (fun m -> m "egress proxy: %s" e);
            let first_line = match String.split_on_char '\n' e with l :: _ -> l | [] -> e in
            (* Goes into each record's problem, which people read. *)
            let reason = Log_text.shown first_line in
            (* A proxy that does not run resolves nothing: one problem. *)
            dns := Proxy_dns.initial;
            clear "proxy-dns";
            raise_all ~kind:"proxy-down"
              (Printf.sprintf
                 "abscind's egress proxy is not running (%s): this sandbox can reach no host, the model \
                  API included. Control retries every minute; check control's log if it lasts."
                 reason));
        let hour_ago = Unix.gettimeofday () -. 3600. in
        Hashtbl.to_seq_keys problems |> List.of_seq
        |> List.iter (fun name ->
               clear_problems ctx name (fun p -> (p.kind = "egress-refused" || p.kind = "egress-refused-more") && p.last < hour_ago));
        (* A first failed lookup is confirmed, or not, sooner. *)
        Eio.Time.sleep ctx.clock (if Proxy_dns.confirm_soon !dns then 10.0 else 60.0);
        loop ()
      in
      loop ());
  (* The agents' model lists, now and when due. *)
  (match https_client (Eio.Stdenv.net env) with
  | Error e -> Logs.warn (fun m -> m "models: no HTTPS client (%s): offering aliases only" e)
  | Ok client ->
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let rec loop () =
            refresh_models ~client ~clock:ctx.clock;
            Eio.Time.sleep ctx.clock 60.0;
            loop ()
          in
          loop ()));
  (* The proxy's facts (abscind-proxy's ABSCIND_PROBLEM lines on its
     stdout), from the proxy's output as it comes; followed again when the
     proxy is recreated, from then on. *)
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec follow () =
        (try
           Eio.Switch.run @@ fun sw ->
           let r, w = Eio.Process.pipe ~sw ctx.mgr in
           let _p =
             Eio.Process.spawn ~sw ctx.mgr ~stdout:w
               [ "sh"; "-c"; "exec podman logs --follow --tail 0 \"$1\" 2> /dev/null"; "sh"; proxy_name ctx ]
           in
           Eio.Flow.close w;
           let reader = Eio.Buf_read.of_flow ~max_size:(64 * 1024) r in
           let rec lines () =
             proxy_fact ctx (Eio.Buf_read.line reader);
             lines ()
           in
           lines ()
         with End_of_file | Eio.Exn.Io _ | Eio.Buf_read.Buffer_limit_exceeded -> ());
        Eio.Time.sleep ctx.clock 2.0;
        follow ()
      in
      follow ());
  let server =
    Cohttp_eio.Server.make_response_action
      ~callback:(fun ((conn_sw, _), _) request body -> handle ctx ~conn_sw request body)
      ()
  in
  let serve socket =
    Cohttp_eio.Server.run ~max_connections:64
      ~on_error:(function
        | Websocket.Connection_done -> ()
        | e -> Logs.warn (fun m -> m "%s" (Log_text.shown ~max:500 (Printexc.to_string e))))
      socket server
  in
  let tcp =
    Eio.Net.listen ~sw ~backlog:32 ~reuse_addr:true (Eio.Stdenv.net env)
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
  in
  let port = match Eio.Net.listening_addr tcp with `Tcp (_, p) -> p | _ -> port in
  let unix =
    Option.map
      (fun path ->
        (try Unix.unlink path with Unix.Unix_error (Unix.ENOENT, _, _) -> ());
        let s = Eio.Net.listen ~sw ~backlog:32 (Eio.Stdenv.net env) (`Unix path) in
        Unix.chmod path 0o600;
        s)
      socket_path
  in
  (* Into the journal (a systemd service), never the token: others may read
     it (the systemd-journal and adm groups). *)
  if Sys.getenv_opt "JOURNAL_STREAM" <> None then
    Printf.printf "control: page at http://127.0.0.1:%d/#token=TOKEN, the token in %s\n" port
      (Option.value token_file ~default:(Filename.concat state_dir "token"))
  else Printf.printf "control: page at http://127.0.0.1:%d/#token=%s\n" port token;
  Printf.printf "control: API at http://127.0.0.1:%d/v1/%s\n%!" port
    (match socket_path with Some p -> " and on " ^ p | None -> "");
  match unix with
  | None -> serve tcp
  | Some u -> Eio.Fiber.both (fun () -> serve tcp) (fun () -> serve u)

let default_state_dir =
  let base =
    match Sys.getenv_opt "XDG_STATE_HOME" with
    | Some d when d <> "" -> d
    | _ -> Filename.concat (Sys.getenv "HOME") ".local/state"
  in
  Filename.concat base "abscind/control"

(* Bounds that make every transfer fail at 0 or below, or never end at
   infinity: a mistake, refused at start (eeaxt9x6). *)
let positive_seconds =
  let parse s =
    match float_of_string_opt s with
    | Some f when f > 0.0 && Float.is_finite f -> Ok f
    | _ -> Error (`Msg (Printf.sprintf "%S is not a number of seconds above 0" s))
  in
  Arg.conv ~docv:"SECONDS" (parse, fun ppf -> Format.fprintf ppf "%g")

let positive_bytes =
  let parse s =
    match int_of_string_opt s with
    | Some n when n > 0 -> Ok n
    | _ -> Error (`Msg (Printf.sprintf "%S is not a number of bytes above 0" s))
  in
  Arg.conv ~docv:"BYTES" (parse, Format.pp_print_int)

let () =
  let port =
    Arg.(value & opt int 8100 & info [ "port" ] ~docv:"PORT" ~doc:"Port on 127.0.0.1 (0: any).")
  in
  let socket =
    Arg.(
      value & opt (some string) None
      & info [ "socket" ] ~docv:"PATH" ~doc:"Also listen on this Unix socket (mode 0600).")
  in
  let state_dir =
    Arg.(
      value & opt string default_state_dir
      & info [ "state-dir" ] ~docv:"DIR"
          ~doc:"Where the control plane's token and sandbox tokens are kept.")
  in
  let image =
    Arg.(
      value & opt string image_default
      & info [ "image" ] ~docv:"IMAGE"
          ~doc:"The default sandbox image (built by the pipeline).")
  in
  let proxy_image =
    Arg.(
      value & opt string proxy_image_default
      & info [ "proxy-image" ] ~docv:"IMAGE"
          ~doc:
            "The egress proxy's image (built by the pipeline). The proxy is started again, its connections \
             dropping, when the image this names changes.")
  in
  let token_file =
    Arg.(
      value & opt (some string) None
      & info [ "token-file" ] ~docv:"FILE"
          ~doc:"Read the control plane's token from FILE instead of DIR/token.")
  in
  let max_import =
    Arg.(
      value & opt positive_bytes (2 * 1024 * 1024 * 1024)
      & info [ "max-import" ] ~docv:"BYTES" ~doc:"The largest git bundle an import takes (default 2 GiB).")
  in
  let max_export =
    Arg.(
      value & opt positive_bytes (2 * 1024 * 1024 * 1024)
      & info [ "max-export" ] ~docv:"BYTES" ~doc:"The largest git bundle an export gives (default 2 GiB).")
  in
  let transfer_deadline =
    Arg.(
      value & opt positive_seconds 120.0
      & info [ "transfer-deadline" ] ~docv:"SECONDS"
          ~doc:"What an export or import may spend in the sandbox (git, the bundle's copies), holding its lock.")
  in
  let transfer_idle =
    Arg.(
      value & opt positive_seconds 30.0
      & info [ "transfer-idle" ] ~docv:"SECONDS"
          ~doc:
            "How long an export's download may take less than one 16 KiB chunk, or an import's upload send \
             nothing, before the client is dropped and the sandbox's transfer slot freed.")
  in
  let injection =
    Arg.(
      value
      & vflag true
          [
            ( true,
              info [ "egress-injection" ]
                ~doc:
                  "Keep the model credential out of sandboxes whose agent allows it, \
                   the egress proxy setting it instead (the default): their records \
                   say egress \"allowlist\"." );
            ( false,
              info [ "no-egress-injection" ]
                ~doc:"Give sandboxes their real model credential (their egress is then \"hosts\")." );
          ])
  in
  exit
    (Cmd.eval
       (Cmd.v
          (Cmd.info "control"
             ~doc:
               "Local control plane for sandboxes, with a web page. For Claude \
                sandboxes whose spec gives no credential, it is taken from \
                CLAUDE_CODE_OAUTH_TOKEN or ANTHROPIC_API_KEY.")
          Term.(
            const run $ port $ socket $ state_dir $ image $ proxy_image $ token_file $ max_import $ max_export $ transfer_deadline $ transfer_idle
            $ injection)))
