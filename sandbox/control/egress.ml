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

(* A pattern's port, and whether it reaches a host on that port: the egress
   proxy's own reading (Egress_policy), so that what control counts is what
   the proxy lets through. Spec's patterns always parse; one that did not
   would reach nothing. *)
let port pattern = match Egress_policy.split_port pattern with Ok (_, p) -> Option.value p ~default:443 | Error _ -> 0

let covers pattern host =
  match Egress_policy.pattern_of_string pattern with
  | Ok p -> Egress_policy.matches p host (port pattern)
  | Error _ -> false

type held_from = Secret_value | Secret_from_control | Env

type reason =
  | Model_host_reached of { pattern : string; host : string }
  | Model_host_other_port of { pattern : string; host : string }
  | Injection_off
  | Not_injectable of string
  | No_keepable of { keepable : string list; given : string list }
  | Holds of (string * held_from) list

type t = Allowlist | Hosts of reason * reason list

(* The safe label only from no reason at all. *)
let of_reasons = function [] -> Allowlist | r :: rs -> Hosts (r, rs)

(* Why a sandbox's egress is not "allowlist" (none: it is): it must reach
   every model API host only through the proxy with control's credential,
   and hold no real credential besides.
   - Reaching: every pattern covering a model host counts, the agent's own
     and egress.allow's; only one for a terminated host on 443 goes
     through control's credential, any other port is a plain tunnel (S7).
     Of egress.allow's, the first is named.
   - Holding (S3): any agent's credential variable, in the spec's secrets
     (by value or from control) or its env, other than the kept one, which
     gets a placeholder. From control implies a credential variable
     (put_sandbox); it is checked here too. *)
let reasons ~injection ~credential (agent : Agent.t) (spec : Spec.t) =
  let kept = keep_credential ~injection ~credential agent spec in
  let is_kept var = match kept with Some (c : Agent.credential) -> c.var = var | None -> false in
  let held =
    List.sort_uniq compare
      (List.filter_map
         (fun (var, (s : Spec.secret)) ->
           if (not (is_kept var)) && (s.source = From_control || List.mem var Agent.credential_vars) then
             Some (var, match s.source with Value _ -> Secret_value | From_control -> Secret_from_control)
           else None)
         spec.secrets
      @ List.filter_map (fun (var, _) -> if List.mem var Agent.credential_vars then Some (var, Env) else None) spec.env)
  in
  let terminated = if kept <> None then agent.model_hosts else [] in
  let allow = List.map (fun h -> (`Agent, h)) agent.model_hosts @ List.map (fun p -> (`Spec, p)) spec.egress_allow in
  let open_to =
    List.concat_map
      (fun h ->
        List.filter_map
          (fun (from, p) -> if covers p h && not (List.mem h terminated && port p = 443) then Some (from, p, h) else None)
          allow)
      model_hosts
  in
  let from_spec =
    match List.find_opt (fun (from, _, _) -> from = `Spec) open_to with
    | Some (_, pattern, host) ->
        [
          (if List.mem host terminated then Model_host_other_port { pattern; host }
           else Model_host_reached { pattern; host });
        ]
    | None -> []
  in
  let own =
    if not (List.exists (fun (from, _, _) -> from = `Agent) open_to) then []
    else if not injection then [ Injection_off ]
    else if not (Agent.injectable agent) then [ Not_injectable agent.name ]
    else
      [
        No_keepable
          {
            keepable =
              List.filter_map
                (fun (c : Agent.credential) -> if c.placeholder <> None then Some c.var else None)
                agent.credentials;
            given = List.map fst (List.filter (fun (v, _) -> List.mem v Agent.credential_vars) spec.secrets);
          };
      ]
  in
  let holding = if held = [] then [] else [ Holds held ] in
  from_spec @ own @ holding

let of_spec ~injection ~credential agent spec = of_reasons (reasons ~injection ~credential agent spec)
let label = function Allowlist -> "allowlist" | Hosts _ -> "hosts"

(* For a person: what to change. Names and patterns only, never a value. *)
let sentence = function
  | Model_host_reached { pattern; host } ->
      Printf.sprintf "egress.allow's %s reaches the model API host %s, where any credential would work" pattern host
  | Model_host_other_port { pattern; host } ->
      Printf.sprintf
        "egress.allow's %s names the model API host %s on a port other than 443, which never goes through control's \
         credential"
        pattern host
  | Injection_off -> "control runs with --no-egress-injection: the credential goes into the sandbox"
  | Not_injectable name -> Printf.sprintf "control cannot keep the %s agent's credential out of the sandbox" name
  | No_keepable { keepable; given } ->
      Printf.sprintf
        "the spec gives no credential control can keep out of the sandbox (only %s, as an environment variable%s)"
        (String.concat " or " keepable)
        (match given with [] -> "" | given -> "; it gives " ^ String.concat ", " given)
  | Holds held ->
      Printf.sprintf
        "the sandbox would hold the real %s (only the credential control keeps gets a placeholder): it could send it \
         out through any host it may reach"
        (String.concat ", " (List.sort_uniq compare (List.map fst held)))

let why = function Allowlist -> None | Hosts (r, rs) -> Some (String.concat "; " (List.map sentence (r :: rs)))
