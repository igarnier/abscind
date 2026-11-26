(* A sandbox's egress label (B2b): "allowlist" or "hosts", and why. A pure
   function of control's injection switch, its credentials, the agent and
   the spec, apart from control so that a table under dune test checks it
   (test_egress), and api_check end to end. *)

let secret_value ~credential (s : Spec.secret) var =
  match s.source with Value v -> v | From_control -> Option.value (credential var) ~default:""

(* The credential control keeps for a sandbox (egress stage b): the first
   of the agent's credentials that has a placeholder and that the spec
   gives as an environment variable, not empty, when injection is on and
   the agent can be made to trust abscind's CA. *)
let keep_credential ~injection ~credential (agent : Agent.t) (spec : Spec.t) =
  if not (injection && Agent.injectable agent) then None
  else
    List.find_map
      (fun (c : Agent.credential) ->
        match (c.placeholder, List.assoc_opt c.var spec.secrets) with
        | Some _, Some ({ mode = Env; _ } as s) when secret_value ~credential s c.var <> "" -> Some c
        | _ -> None)
      agent.credentials

(* Every agent's model API hosts: a sandbox that reaches one of them
   without control's credential could use any credential there. *)
let model_hosts = List.sort_uniq compare (List.concat_map (fun (a : Agent.t) -> a.model_hosts) Agent.all)

(* A normalized egress pattern ([host], [host:port], [*.domain],
   [*.domain:port]): its host part, and its port (443 when none). *)
let split_pattern pattern =
  match String.rindex_opt pattern ':' with
  | Some i -> (String.sub pattern 0 i, String.sub pattern (i + 1) (String.length pattern - i - 1))
  | None -> (pattern, "443")

(* Whether a pattern reaches [host], on whatever port. *)
let covers pattern host =
  let p, _ = split_pattern pattern in
  p = host
  || String.starts_with ~prefix:"*." p
     && String.ends_with ~suffix:("." ^ String.sub p 2 (String.length p - 2)) host

(* A sandbox's egress, as its record will say: "allowlist" when the
   sandbox reaches every model API host only through the proxy with
   control's credential, and holds no real credential besides; else
   "hosts", and every reason why (for a person: what to change).
   - Reaching: every pattern covering a model host counts, the agent's own
     and egress.allow's; only one for a terminated host on 443 goes
     through control's credential, any other port is a plain tunnel (S7).
   - Holding (S3): any agent's credential variable, in the spec's secrets
     (by value or from control) or its env, other than the kept one, which
     gets a placeholder. From control implies a credential variable
     (put_sandbox); it is checked here too. *)
let of_spec ~injection ~credential (agent : Agent.t) (spec : Spec.t) =
  let kept = keep_credential ~injection ~credential agent spec in
  let is_kept var = match kept with Some (c : Agent.credential) -> c.var = var | None -> false in
  let held =
    List.sort_uniq compare
      (List.filter_map
         (fun (var, (s : Spec.secret)) ->
           if (not (is_kept var)) && (s.source = From_control || List.mem var Agent.credential_vars) then Some var
           else None)
         spec.secrets
      @ List.filter_map (fun (var, _) -> if List.mem var Agent.credential_vars then Some var else None) spec.env)
  in
  let terminated = if kept <> None then agent.model_hosts else [] in
  let allow = List.map (fun h -> (`Agent, h)) agent.model_hosts @ List.map (fun p -> (`Spec, p)) spec.egress_allow in
  let open_to =
    List.concat_map
      (fun h ->
        List.filter_map
          (fun (from, p) ->
            if covers p h && not (List.mem h terminated && snd (split_pattern p) = "443") then Some (from, p, h)
            else None)
          allow)
      model_hosts
  in
  let from_spec =
    match List.find_opt (fun (from, _, _) -> from = `Spec) open_to with
    | Some (_, p, h) ->
        [
          if List.mem h terminated then
            Printf.sprintf
              "egress.allow's %s names the model API host %s on a port other than 443, which never goes through \
               control's credential"
              p h
          else Printf.sprintf "egress.allow's %s reaches the model API host %s, where any credential would work" p h;
        ]
    | None -> []
  in
  let own =
    if not (List.exists (fun (from, _, _) -> from = `Agent) open_to) then []
    else if not injection then [ "control runs with --no-egress-injection: the credential goes into the sandbox" ]
    else if not (Agent.injectable agent) then
      [ Printf.sprintf "control cannot keep the %s agent's credential out of the sandbox" agent.name ]
    else
      let keepable =
        List.filter_map (fun (c : Agent.credential) -> if c.placeholder <> None then Some c.var else None) agent.credentials
      in
      [
        Printf.sprintf
          "the spec gives no credential control can keep out of the sandbox (only %s, as an environment variable%s)"
          (String.concat " or " keepable)
          (match List.filter (fun (v, _) -> List.mem v Agent.credential_vars) spec.secrets with
          | [] -> ""
          | given -> "; it gives " ^ String.concat ", " (List.map fst given));
      ]
  in
  let holding =
    if held = [] then []
    else
      [
        Printf.sprintf
          "the sandbox would hold the real %s (only the credential control keeps gets a placeholder): it could send \
           it out through any host it may reach"
          (String.concat ", " held);
      ]
  in
  match from_spec @ own @ holding with [] -> ("allowlist", None) | why -> ("hosts", Some (String.concat "; " why))
