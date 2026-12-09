(* The egress proxy's container: kept running, its networks, its DNS server,
   and what it reports. *)

open Helpers
open Context
open Podman
open Problems
open Sandbox
open Images
open Policy
open Container_logs

(* Attaches a sandbox's network to the proxy, as egress-proxy. *)
let connect_proxy ctx net =
  match podman ctx [ "network"; "connect"; "--alias"; proxy_alias; net; proxy_name ctx ] with
  | Ok _ -> Ok ()
  | Error e when already_connected e -> Ok ()
  | Error e -> Error ("egress: " ^ e)

(* Removes a sandbox's network, detached from the proxy first: [podman
   network rm --force] would remove the proxy with it. *)
let remove_network ctx (name : Spec.Name.t) =
  let net = sandbox_network name in
  ignore (podman ctx [ "network"; "disconnect"; "--force"; net; proxy_name ctx ]);
  ignore (podman ctx [ "network"; "rm"; net ])

(* The proxy's network out names Podman's DNS forwarder as its server
   (Proxy_dns says why). Podman records the forwarder once its rootless
   network namespace exists, in a file that is not an interface of Podman's:
   if it cannot be read, nothing is changed, and the lookups of the minute
   loop tell whether that matters. Rootful Podman has no forwarder and no
   such file: nothing to do. A failure is logged when it appears, never
   returned: the proxy runs. Under the proxy's lock. *)
let set_proxy_dns ctx =
  let ( let* ) = Result.bind in
  let root =
    match ctx.podman_run_root with
    | Some r -> Ok r
    | None ->
        let* out = podman ctx [ "info"; "--format"; "{{.Host.Security.Rootless}} {{.Store.RunRoot}}" ] in
        let out = String.trim out in
        let* r =
          if String.starts_with ~prefix:"false " out then Ok None
          else if String.starts_with ~prefix:"true /" out then Ok (Some (String.sub out 5 (String.length out - 5)))
          else Error ("podman info: " ^ out)
        in
        ctx.podman_run_root <- Some r;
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
  | Unchanged -> ctx.proxy_dns_not_set <- None
  | Set { now; before } ->
      ctx.proxy_dns_not_set <- None;
      Logs.info (fun m ->
          m "egress proxy: its network's DNS server set to %s (was %s)" (String.concat ", " now)
            (if before = [] then "none" else String.concat ", " before))
  | Not_set e ->
      if ctx.proxy_dns_not_set <> Some e then
        Logs.warn (fun m -> m "egress proxy: its network's DNS server not checked or set: %s" (Log_text.shown ~max:300 e));
      ctx.proxy_dns_not_set <- Some e

(* Whether the proxy resolves a model host. *)
let proxy_dns_host = List.hd Agent.claude.model_hosts

let proxy_lookup ctx =
  (* The command's own bound is 5 s: past 10, it is Podman that hangs. *)
  match
    podman_by ctx ~deadline:(Eio.Time.now ctx.clock +. 10.0)
      ([ "exec"; proxy_name ctx ] @ Proxy_dns.lookup_command proxy_dns_host)
  with
  | Ok out -> Proxy_dns.lookup_of (Ok out)
  | Error (`Failed e) -> Proxy_dns.lookup_of (Error e)
  | Error `Timeout -> Proxy_dns.lookup_of (Error "podman exec did not end within 10 s")

(* Raises or clears "ca-replaced" on a sandbox in [state], by its copy of the
   CA and the [present] one; whether it is raised. *)
let check_sandbox_ca ctx ~present ~state name =
  let live = match state with Running | Paused -> true | Creating | Exited | Deleting | Other _ -> false in
  let outdated = Ca.outdated ~present ~copy:(Ca.read (sandbox_ca_file ctx name)) ~live in
  if outdated then
    raise_problem name ~kind:"ca-replaced" ~key:"ca-replaced"
      "abscind's CA was replaced since this sandbox started: its agent does not trust the egress proxy for the \
       model API, so its calls there fail. Suspend it with mode=stop (add force=1 if a turn is in progress), then \
       resume it: it then trusts the new CA, its workspace and settings kept. A pause does not help."
  else clear_problems name (fun p -> p.kind = "ca-replaced");
  outdated

(* The same on every sandbox: the names of those that trust another CA. What
   cannot be read changes nothing. *)
let check_sandboxes_ca ctx =
  match (Ca.read (Ca.cert_file (ca_dir ctx)), list_sandboxes ctx) with
  | None, _ -> Error "no certificate"
  | _, Error e -> Error e
  | Some present, Ok l ->
      Ok (List.filter_map (fun s -> if check_sandbox_ca ctx ~present ~state:s.state s.name then Some s.name else None) l)

(* The file of a proxy's start, written before the earlier one is removed and
   removed once the new one is ready, its networks attached: with it there, a
   proxy that runs may be without them. *)
let unfinished_file ctx = Filename.concat ctx.state_dir "proxy-starting"
let proxy_unfinished ctx = Sys.file_exists (unfinished_file ctx)

(* Whether the proxy's container runs, from whatever image, wholly started. *)
let proxy_running ctx =
  (not (proxy_unfinished ctx))
  &&
  match podman ctx [ "inspect"; "--format"; "{{.State.Running}}"; proxy_name ctx ] with
  | Ok out -> String.trim out = "true"
  | Error _ -> false

(* The proxy runs, from its image: started, or started again when it
   stopped or the image changed, its sandboxes' networks attached again. The
   errors say which proxy there is:
   - [`Image]: the image was refused or is missing, or control could not write
     the file of the start, found before anything was touched: a proxy that ran
     still runs;
   - [`Down]: the new one could not be started, or not wholly (the list of the
     sandboxes' networks, its readiness). It is removed, so that the next pass
     starts again from nothing.
   A podman command that hangs raises Hung, before anything was touched or
   after: [proxy_unfinished] says which. After, the removal is tried, and the
   file keeps the next pass from taking a proxy without its networks for a good
   one.
   A sandbox's network that cannot be attached is logged and passed over, so
   that one does not keep the proxy from the others: [attach_missing] tries
   again, each minute.
   Its network's DNS server is set also when it already runs: a sandbox's
   creation, which calls this, then creates a network, and that is when
   aardvark-dns reloads. *)
(* This control's sandboxes' networks: those labelled with its proxy's id
   when they were made. Another control's on this Podman are its own
   proxy's. *)
let own_networks ctx =
  Result.map lines
    (podman ctx [ "network"; "ls"; "--filter"; "label=abscind.egress-of=" ^ proxy_id ctx; "--format"; "{{.Name}}" ])

let ensure_proxy ctx =
  let ( let* ) = Result.bind in
  Locks.with_lock ctx.locks (proxy_name ctx) @@ fun () ->
  let p = proxy_name ctx in
  let remove () = ignore (podman ctx ~waits:2. [ "rm"; "--force"; "--time"; "2"; p ]) in
  let start want =
    let out = proxy_out_network ctx in
    let* there = exists ctx `Network out in
    let* () =
      if there then Ok ()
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
    let* nets = own_networks ctx in
    List.iter
      (fun n -> match connect_proxy ctx n with Ok () -> () | Error e -> Logs.warn (fun m -> m "%s" e))
      nets;
    let deadline = Eio.Time.now ctx.clock +. 30.0 in
    let rec wait () =
      match podman ctx [ "logs"; p ] with
      | Ok o when contains o "PROXY_READY" -> Files.remove (unfinished_file ctx)
      | _ when Eio.Time.now ctx.clock >= deadline ->
          let logs = Result.value (podman ctx [ "logs"; p ]) ~default:"" in
          Error ("the egress proxy did not start:\n" ^ logs)
      | _ ->
          Eio.Time.sleep ctx.clock 0.2;
          wait ()
    in
    wait ()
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
      | Ok out when String.trim out = String.concat " " [ "true"; want; log_driver ] && not (proxy_unfinished ctx) ->
          set_proxy_dns ctx;
          Ok ()
      | _ -> (
          match write_private (unfinished_file ctx) "" with
          | Error e -> Error (`Image e)
          | Ok () -> (
              remove ();
              match start want with
              | Error e ->
                  remove ();
                  Error (`Down e)
              | exception (Hung _ as e) ->
                  (try remove () with Hung _ -> ());
                  raise e
              | Ok () ->
                  Logs.info (fun m -> m "egress proxy %s started" p);
                  (* A new proxy reads the policy afresh and says again what it
                     leaves out. *)
                  clear_problems_everywhere (fun p -> p.kind = "egress-policy-unread");
                  Ok ())))

(* The networks the proxy is on. *)
let proxy_networks ctx =
  Result.map lines
    (podman ctx
       [ "inspect"; "--format"; "{{range $n, $v := .NetworkSettings.Networks}}{{println $n}}{{end}}"; proxy_name ctx ])

(* Each sandbox, not each network: one that a DELETE could not remove has no
   sandbox any more, and stays as it is.

   Under the sandbox's lock, without which a network could be attached between a
   DELETE's disconnect and its removal, which would then fail; and not under the
   proxy's, which a creation takes while it holds its sandbox's. So a creation
   can replace the proxy meanwhile: after a failure, what there is now counts. *)
let attach_missing ctx =
  let kind = "proxy-detached" in
  let clear name = clear_problems name (fun p -> p.kind = kind) in
  let detached (name : Spec.Name.t) e =
    Logs.warn (fun m -> m "%s: not attached to the egress proxy: %s" (name :> string) (Log_text.shown ~max:300 e));
    raise_problem name ~kind ~key:kind
      "abscind's egress proxy is not attached to this sandbox's network: this sandbox can reach no host, the model \
       API included. Control tries again every minute; check control's log if it lasts."
  in
  (* Half made, it may have no network yet, and is made again by a PUT. *)
  let concerned s =
    s.sandbox_egress <> Egress_open && s.state <> Deleting
    && match s.starting with Some (Create _) -> false | Some Resume | None -> true
  in
  let attach (name : Spec.Name.t) =
    let net = sandbox_network name in
    match find_sandbox ctx name with
    | Error e -> Logs.warn (fun m -> m "egress proxy: %s" e)
    | Ok None -> ()
    | Ok (Some s) when not (concerned s) -> ()
    | Ok (Some _) -> (
        match connect_proxy ctx net with
        | Ok () ->
            Logs.info (fun m -> m "%s: attached to the egress proxy again" (name :> string));
            clear name
        | Error e -> (
            if proxy_running ctx then
              match proxy_networks ctx with
              | Ok l when List.mem net l -> clear name
              | Ok _ -> detached name e
              | Error _ -> ())
        | exception (Hung e as hung) ->
            detached name e;
            raise hung)
  in
  (* Only this control's sandboxes (7rk5ashr): [list_sandboxes] has every
     control's on this Podman, and another control's network is its proxy's.
     Ours are those whose network has our proxy's label, as at the proxy's
     start. *)
  match (proxy_networks ctx, own_networks ctx, list_sandboxes ctx) with
  | Error e, _, _ | _, Error e, _ | _, _, Error e ->
      Logs.warn (fun m -> m "egress proxy: which sandboxes it is attached to is not known: %s" (Log_text.shown ~max:300 e))
  | Ok networks, Ok own, Ok sandboxes ->
      List.iter
        (fun s ->
          if not (List.mem (sandbox_network s.name) own) then ()
          else if List.mem (sandbox_network s.name) networks then clear s.name
          else if concerned s then
            (* Held: an operation is under way, for minutes if it is a transfer. *)
            ignore (Locks.try_with_lock ctx.locks (s.name :> string) (fun () -> attach s.name)))
        sandboxes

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
        match (string_member "kind" j, Option.bind (string_member "sandbox" j) Spec.Name.of_string, string_member "host" j, member "port" j) with
        | Some "egress-refused", Some name, Some host, Some (`Int port)
          when String.length host <= 253 ->
            (* A reason the proxy gives (none from proxies before it):
               "terminated-port", a model host the proxy sets control's
               credential for, on another port than 443. *)
            let terminated_port = string_member "reason" j = Some "terminated-port" in
            raise_problem name ~kind:"egress-refused"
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
        | Some "egress-policy-invalid", Some name, _, _ ->
            let reason =
              match string_member "reason" j with
              | Some r -> Log_text.shown r
              | None -> ""
            in
            raise_problem name ~kind:"egress-policy-unread" ~key:"egress-policy-unread"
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
        | Some "model-credential-rejected", Some name, _, _ ->
            let status = match member "status" j with Some (`Int s) -> s | _ -> 401 in
            raise_problem name ~kind:"model-credential-rejected" ~key:"model-credential-rejected"
              ~detail:[ ("status", `Int status) ]
              (Printf.sprintf
                 "The model API rejected the credential control holds for this sandbox (HTTP %d): the agent \
                  cannot work. Renew it (the spec's secret, or the variable in control's environment) and \
                  recreate the sandbox."
                 status)
        | Some "model-quota", Some name, _, _ ->
            let retry =
              match string_member "retryAfter" j with Some r when String.length r <= 64 -> Some (Log_text.shown r) | _ -> None
            in
            raise_problem name ~kind:"model-quota" ~key:"model-quota"
              ~detail:(match retry with Some r -> [ ("retryAfter", `String r) ] | None -> [])
              (Printf.sprintf
                 "The model API refused this sandbox's requests for its quota or rate limits (HTTP 429)%s. It \
                  clears with the next request that succeeds."
                 (match retry with Some r -> "; retry after " ^ r | None -> ""))
        | Some "model-ok", Some name, _, _ ->
            clear_problems name (fun p -> p.kind = "model-credential-rejected" || p.kind = "model-quota")
        | _ -> ())
