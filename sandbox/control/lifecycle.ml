(* Creating and deleting sandboxes. *)

open Helpers
open Context
open Podman
open Problems
open Sandbox
open Credentials
open Images
open Volumes
open Policy
open Container_logs
open Proxy

(* The containers, by Podman's filter: their ids. *)
let containers ctx filter =
  Result.map lines (podman ctx [ "ps"; "--all"; "--no-trunc"; "--filter"; filter; "--format"; "{{.ID}}" ])

let of_name (name : Spec.Name.t) = "name=^" ^ (name :> string) ^ "$"

(* Removes a container, by name or id. After [podman rm] failed, whether there
   is one at all ([filter]) is looked at: nothing to remove is not a failure. *)
let remove_container ctx ~filter which =
  match podman ctx ~waits:5. [ "rm"; "--force"; "--time"; "5"; which ] with
  | Ok _ -> Ok ()
  | Error e -> (
      match containers ctx filter with Ok [] -> Ok () | Ok _ | Error _ -> Error ("removing the container: " ^ e))

(* The directory, which holds the sandbox's credential, and its place in the
   policy: neither needs Podman. *)
let remove_directory ctx name =
  match rm_rf (sandbox_dir ctx name) with
  | () ->
      forget_problems name;
      Result.iter_error (fun e -> Logs.warn (fun m -> m "%s" e)) (write_policy ctx);
      Ok ()
  | exception ((Unix.Unix_error _ | Sys_error _) as e) -> Error ("removing the sandbox's directory: " ^ Files.message e)

(* The network and the secrets. Their own failures are passed over: they hold
   no work, and the next creation or deletion finds them by name. *)
let remove_network_and_secrets ctx (name : Spec.Name.t) =
  remove_network ctx name;
  match podman ctx [ "secret"; "ls"; "--format"; "{{.Name}}" ] with
  | Ok out ->
      List.iter
        (fun s -> if String.starts_with ~prefix:((name :> string) ^ "-") s then ignore (podman ctx [ "secret"; "rm"; s ]))
        (lines out)
  | Error _ -> ()

(* Both volumes. Never with --force, which removes a container that uses one.
   One that was not there is no failure: after an error, what is left is
   looked at. *)
let remove_volumes ctx (name : Spec.Name.t) =
  let both = [ workspace_volume name; agent_volume name ] in
  let errors =
    List.filter_map
      (fun v -> match podman ctx [ "volume"; "rm"; v ] with Ok _ -> None | Error e -> Some e)
      both
  in
  if errors = [] then Ok ()
  else
    match podman ctx [ "volume"; "ls"; "--format"; "{{.Name}}" ] with
    | Ok out when not (List.exists (fun v -> List.mem v both) (lines out)) -> Ok ()
    | Ok _ | Error _ -> Error (`Volumes_left ("removing the volumes: " ^ String.concat "; " errors))

(* Removes everything a sandbox owns. The container first: while it may be
   there, its directory stays, with the file of a start that did not finish.
   The volumes come last, so that after any other error they are all still
   there. A volume that stays is an error, unlike a network: it would be reused
   by the next sandbox of the key, which is taken to start afresh. *)
let delete_sandbox ?(keep_volumes = false) ctx (name : Spec.Name.t) =
  let ( let* ) = Result.bind in
  let untouched r = Result.map_error (fun e -> `Volumes_untouched e) r in
  let* () = untouched (remove_container ctx ~filter:(of_name name) (name :> string)) in
  let* () = untouched (remove_directory ctx name) in
  remove_network_and_secrets ctx name;
  let* () = if keep_volumes then Ok () else remove_volumes ctx name in
  Logs.info (fun m -> m "deleted %s%s" (name :> string) (if keep_volumes then " (volumes kept)" else ""));
  Ok ()

(* What a creation that did not finish left, or an earlier sandbox of the key:
   everything but the volumes, which a recreated sandbox reuses. Its container
   is the one with the creation's value, if the file says that one was
   started, and no other. If there is still a container of that name, it is
   someone else's, and so may be the network and the secrets: only our own
   directory goes. *)
let clean_up ctx (name : Spec.Name.t) =
  let ( let* ) = Result.bind in
  let* () =
    match read_starting ctx name with
    | None | Some Resume -> Ok ()
    | Some (Create r) ->
        let filter = Printf.sprintf "label=%s=%s" creation_label r in
        let* ids = containers ctx filter in
        List.fold_left
          (fun acc id ->
            let* () = acc in
            remove_container ctx ~filter id)
          (Ok ()) ids
  in
  let* () = remove_directory ctx name in
  let* others = containers ctx (of_name name) in
  if others = [] then remove_network_and_secrets ctx name;
  Ok ()

let ready_within = 30.0

(* agentd's readiness line, printed after [since] (epoch seconds) if given:
   a container started again still has its earlier runs' lines. *)
let wait_ready (ctx : _ ctx) ?since (name : Spec.Name.t) =
  (* Whole seconds: every Podman reads them. *)
  let since = match since with Some t -> [ "--since"; string_of_int (truncate t) ] | None -> [] in
  let deadline = Eio.Time.now ctx.clock +. ready_within in
  let rec wait () =
    match podman ctx (("logs" :: since) @ [ (name :> string) ]) with
    | Ok out when contains out "AGENTD_READY" -> Ok ()
    | _ when Eio.Time.now ctx.clock >= deadline -> Error `Not_ready
    | _ -> (
        match podman ctx [ "inspect"; "--format"; "{{.State.Running}}"; (name :> string) ] with
        | Ok "true\n" | Ok "true" ->
            Eio.Time.sleep ctx.clock 0.2;
            wait ()
        | _ -> Error `Stopped)
  in
  wait ()

let not_ready = Printf.sprintf "agentd did not become ready within %g s" ready_within

let image_not_found image = Printf.sprintf "image %s not found: build it with the pipeline (sandbox/)" image

(* Everything a sandbox's container needs, made before it: the arguments of
   its [podman run]. *)
let prepare_sandbox (ctx : _ ctx) ~(name : Spec.Name.t) ~key ~image ~fingerprint ~creation (spec : Spec.t) =
  let ( let* ) = Result.bind in
  let* there = image_exists ctx image in
  let* () = if there then Ok () else Error (image_not_found image) in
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
  let* reused = volume_exists ctx (workspace_volume name) in
  let* () =
    List.fold_left
      (fun acc v ->
        let* () = acc in
        let* there = volume_exists ctx v in
        if there then Ok ()
        else
          let* _ =
            podman ctx
              ([ "volume"; "create" ]
              @ List.concat_map
                  (fun (k, v) -> [ "--label"; k ^ "=" ^ v ])
                  ([ ("abscind.volume-of", (name :> string)); ("abscind.key", key) ] @ spec.labels)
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
  remove_network ctx name;
  let* _ =
    podman ctx
      [
        "network"; "create"; "--internal";
        "--label"; "abscind.egress-of=" ^ proxy_id ctx; "--label"; "abscind.network-of=" ^ (name :> string); net;
      ]
  in
  let* () = connect_proxy ctx net in
  let proxy_url = Printf.sprintf "http://%s:%s@%s:%d" (name :> string) proxy_token proxy_alias proxy_port in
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
    (match Models_cache.models_for ctx.models agent with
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
      (label, (name :> string));
      ("abscind.key", key);
      (creation_label, creation);
      ("abscind.agent", spec.agent);
      ("abscind.mode", Spec.mode_text spec.mode);
      ("abscind.spec", fingerprint);
      ("abscind.volumes-reused", string_of_bool reused);
      ("abscind.egress", Egress.label_text sandbox_egress);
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
  (* The container's own cgroup, writable (Podman mounts it read-only
     otherwise): agentd gives the agent a subtree of it, so that what the
     agent starts can be ended whole (5czy1k4d). Only agentd, root, can
     write there, and the limits above hold anyway: Podman sets them on the
     enclosing cgroup too, which is outside the container's view. *)
  Ok
    ([ "run"; "--detach"; "--name"; (name :> string) ]
    @ List.concat_map (fun (k, v) -> [ "--label"; k ^ "=" ^ v ]) labels
    @ [
        "--init"; "--user"; "0";
        "--cap-drop=all"; "--cap-add=SETUID,SETGID";
        "--security-opt"; "no-new-privileges";
        "--security-opt"; "unmask=/sys/fs/cgroup";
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

(* [`Name_in_use] is for the sandbox's own [podman run] alone: the proxy's
   error, or the container's log, can hold the same words. *)
let start_sandbox ctx ~name ~key ~image ~fingerprint spec =
  let ( let* ) = Result.bind in
  let failed r = Result.map_error (fun e -> `Failed e) r in
  (* The value that says which container is this creation's. *)
  let creation = random_hex 16 in
  let* run = failed (prepare_sandbox ctx ~name ~key ~image ~fingerprint ~creation spec) in
  let* () = failed (write_starting ctx name (Create creation)) in
  let* () =
    match podman ctx run with
    | Error e when name_in_use e -> Error `Name_in_use
    | Error e -> Error (`Failed e)
    | Ok _ -> (
        (* 6. Wait for agentd's readiness line. *)
        match wait_ready ctx name with
        | Ok () -> Ok ()
        | Error `Not_ready -> Error (`Failed not_ready)
        | Error `Stopped ->
            let logs = Result.value (podman ctx [ "logs"; (name :> string) ]) ~default:"" in
            Error (`Failed ("the container stopped:\n" ^ logs)))
  in
  (* Left there, it would make every later PUT create the sandbox again. *)
  failed (remove_starting ctx name)

type put_result =
  | Created of sandbox
  | Existing of sandbox
  | Conflict of string * sandbox option
  | Invalid of string
  | Egress_refused of string  (** egress.require: why it would not be "allowlist". *)
  | Image_refused of string  (** The image speaks another interface (agent/PROTOCOL). *)
  | Image_lacks_agent of string  (** The image does not have the spec's agent: why. *)
  | Failed of string

(* A spec's model that its agent would not run, as the creation's error
   (f2n0myx4): only for an agent that runs its default instead, and only
   when control has its list. On a miss this may fetch the list again, up
   to 15 s, under this sandbox's lock alone (Locks are per name). *)
let unlisted_model (ctx : _ ctx) (agent : Agent.t) (spec : Spec.t) =
  match (spec.model, agent.models_api) with
  | Some m, Some { unlisted = `Runs_default; _ } -> (
      match Models_cache.check_model ctx.models agent m with
      | `Listed | `No_list -> None
      | `Unlisted ids ->
          let shown = if List.length ids > 20 then List.filteri (fun i _ -> i < 20) ids @ [ "…" ] else ids in
          Some (Printf.sprintf "model: %s runs only the models in its list: %s" agent.name (String.concat ", " shown)))
  | _ -> None

(* PUT /v1/sandboxes/KEY: create the sandbox of KEY unless it exists. *)
let put_sandbox (ctx : _ ctx) ~key (spec : Spec.t) =
  let name = Spec.Name.of_key key in
  let image = Option.value spec.image ~default:(agent_image ctx (agent_of spec)) in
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
  (* What cannot be removed is logged: the operation's own outcome is the
     answer. *)
  let clean_up_after what =
    let not_done e = Logs.warn (fun m -> m "%s: not cleaned up after %s: %s" (name :> string) what (Log_text.shown ~max:1000 e)) in
    match clean_up ctx name with Ok () -> () | Error e -> not_done e | exception Hung e -> not_done e
  in
  let half_made s = match s.starting with Some (Create _) -> true | Some Resume | None -> false in
  let found = find_sandbox ctx name in
  (match (found, read_starting ctx name) with
  | Ok (Some s), Some (Create _) when not (half_made s) ->
      (* Our creation did not finish, and the container is another's. *)
      clean_up_after "a creation that met another's container"
  | _ -> ());
  match found with
  | Error e -> Failed e
  | Ok (Some s) when s.key <> Some key ->
      Conflict (Printf.sprintf "sandbox %s exists for another key" (name :> string), None)
  | Ok (Some s) when (not (half_made s)) && s.fingerprint <> Some fingerprint ->
      Conflict ("a sandbox exists for this key with a different spec", Some s)
  | Ok (Some s) when not (half_made s) -> Existing s
  (* None, or what a creation that did not finish left: removed below. *)
  | Ok _ -> (
      match (missing_credential, egress_of ctx agent spec) with
      | Some e, _ -> Invalid e
      | None, _ when spec.model <> None && agent.model_var = None ->
          Invalid (Printf.sprintf "model: the %s agent has no model to choose" agent.name)
      | None, _
        when spec.model <> None
             && (match agent.model_var with Some v -> List.mem_assoc v spec.env | None -> false) ->
          Invalid (Printf.sprintf "model and env.%s: give the model once" (Option.get agent.model_var))
      | None, Hosts (r, rs) when spec.egress_require -> Egress_refused (Egress.explain r rs)
      | None, _ -> (
        match
          let ( let* ) = Result.bind in
          let* () = match unlisted_model ctx agent spec with Some e -> Error (`Unlisted e) | None -> Ok () in
          let* there = Result.map_error (fun e -> `Unreadable e) (image_exists ctx image) in
          let* () = if there then Ok () else Error `Not_found in
          let* () = check_image ctx image agent in
          Result.map_error (fun e -> `Cleanup e) (clean_up ctx name)
        with
        | Error (`Unlisted e) -> Invalid e
        | Error `Not_found -> Invalid (image_not_found image)
        | Error (`Interface e) -> Image_refused e
        | Error (`Lacks_agent e) -> Image_lacks_agent e
        | Error (`Unreadable e | `Cleanup e) -> Failed e
        | Ok () -> (
            Hashtbl.replace ctx.creating name ();
            let result =
              Fun.protect
                ~finally:(fun () ->
                  Hashtbl.remove ctx.creating name;
                  Changes.changed name)
                (fun () ->
                  (* An exception is a failure like the others: its cleanup
                     below then runs. *)
                  match start_sandbox ctx ~name ~key ~image ~fingerprint spec with
                  | result -> result
                  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
                  | exception Hung e -> Error (`Hung e)
                  | exception e -> Error (`Failed (Printexc.to_string e)))
            in
            let failed e =
              (* Podman's error can quote what the spec put on its command line. *)
              Logs.warn (fun m -> m "creating %s failed: %s" (name :> string) (Log_text.shown ~max:1000 e));
              (* Its volumes are new unless a previous sandbox left them; they
                 are kept, as a delete with keepVolume would have. *)
              clean_up_after "its failed creation"
            in
            match result with
            | Ok () -> (
                Logs.info (fun m -> m "created %s for %S (%s)" (name :> string) key spec.agent);
                match find_sandbox ctx name with
                | Ok (Some s) -> Created s
                | Ok None -> Failed "the sandbox vanished after its creation"
                | Error e -> Failed e)
            | Error `Name_in_use ->
                (* Someone else created it meanwhile (another control on this
                   Podman): theirs stays, our directory goes. *)
                clean_up_after "a creation that met another's container";
                Conflict (Printf.sprintf "sandbox %s was created by someone else meanwhile" (name :> string), None)
            | Error (`Failed e) ->
                failed e;
                Failed e
            | Error (`Hung e) ->
                failed e;
                raise (Hung e))))
