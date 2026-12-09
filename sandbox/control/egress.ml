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

(* Every agent's model API hosts, those it does not use included: a sandbox
   that reaches one of them without control's credential could use any
   credential there. The ones agents use first, so that a reason names the
   best known of those a pattern reaches. *)
let model_hosts =
  List.fold_left
    (fun acc h -> if List.mem h acc then acc else acc @ [ h ])
    []
    (List.concat_map (fun (a : Agent.t) -> a.model_hosts) Agent.all
    @ List.concat_map (fun (a : Agent.t) -> a.other_model_hosts) Agent.all)

let covers p host = Egress_policy.(matches p host (pattern_port p))

type held_from = Secret_value | Secret_from_control | Env

type not_kept = As_file | Control_has_none

type reason =
  | Model_host_reached of { pattern : string; host : string }
  | Model_host_other_port of { pattern : string; host : string }
  | Injection_off
  | Not_injectable of string
  | No_keepable of { keepable : string list; given : (string * not_kept list) list }
  | Holds of (string * held_from) list
  | Unreadable_pattern of string

type t = Allowlist | Hosts of reason * reason list

(* The safe label only from no reason at all. *)
let of_reasons = function [] -> Allowlist | r :: rs -> Hosts (r, rs)

(* Why a sandbox's egress is not "allowlist" (none: it is): it must reach
   every model API host only through the proxy with control's credential,
   and hold no real credential besides.
   - Reaching: every pattern covering a model host counts, the agent's own
     and egress.allow's; only one for a terminated host on 443 goes
     through control's credential. On any other port, a host that is not
     terminated is a plain tunnel (S7); one that is, the proxy refuses
     (S7b, terminated-port), so the entry reaches nothing, yet it still
     counts: the label could be allowlist there, and is kept at hosts, a
     spec naming such an entry being a mistake to fix.
     Each of egress.allow's is named, with one host it reaches, so that all
     can be fixed in one go (qzvmbjts).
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
  let allow =
    List.map (fun h -> (`Agent, h, Egress_policy.pattern_of_string h)) agent.model_hosts
    @ List.map (fun p -> (`Spec, Egress_policy.pattern_to_string p, Ok p)) spec.egress_allow
  in
  (* A model host the proxy would not read is a reason of its own: what it
     reaches is not known, so it never counts as reaching nothing. *)
  let unreadable = List.filter_map (function _, text, Error _ -> Some (Unreadable_pattern text) | _ -> None) allow in
  let open_to =
    List.concat_map
      (fun h ->
        List.filter_map
          (function
            | from, text, Ok p when covers p h && not (List.mem h terminated && Egress_policy.pattern_port p = 443) ->
                Some (from, text, h)
            | _ -> None)
          allow)
      model_hosts
  in
  let from_spec =
    List.filter_map
      (fun text ->
        let hosts = List.filter_map (fun (from, p, h) -> if from = `Spec && p = text then Some h else None) open_to in
        (* A host it does reach, rather than one the proxy refuses. *)
        match (List.find_opt (fun h -> not (List.mem h terminated)) hosts, hosts) with
        | Some host, _ -> Some (Model_host_reached { pattern = text; host })
        | None, host :: _ -> Some (Model_host_other_port { pattern = text; host })
        | None, [] -> None)
      (Spec.egress_allow_text spec)
  in
  let own =
    if not (List.exists (fun (from, _, _) -> from = `Agent) open_to) then []
    else if not injection then [ Injection_off ]
    else if not (Agent.injectable agent) then [ Not_injectable agent.name ]
    else
      let keepable =
        List.filter_map (fun (c : Agent.credential) -> if c.placeholder <> None then Some c.var else None) agent.credentials
      in
      (* Each of [keep_credential]'s conditions the secret does not meet. *)
      let not_kept var (s : Spec.secret) =
        if not (List.mem var keepable) then []
        else
          (if s.mode = File then [ As_file ] else [])
          @ if secret_value ~credential s var = "" then [ Control_has_none ] else []
      in
      let given =
        List.filter_map
          (fun (v, s) -> if List.mem v Agent.credential_vars then Some (v, not_kept v s) else None)
          spec.secrets
      in
      [ No_keepable { keepable; given } ]
  in
  let holding = if held = [] then [] else [ Holds held ] in
  unreadable @ from_spec @ own @ holding

let of_spec ~injection ~credential agent spec = of_reasons (reasons ~injection ~credential agent spec)

type label =
  | Egress_open
      (** Made before the egress proxy, or with a label that this control does
          not know. Control raises no "proxy-down" or "proxy-dns" on it. *)
  | Egress_hosts
  | Egress_allowlist

let label = function Allowlist -> Egress_allowlist | Hosts _ -> Egress_hosts
let label_text = function Egress_open -> "open" | Egress_hosts -> "hosts" | Egress_allowlist -> "allowlist"

(* A text this control does not know reads as "open", as clients are told
   to read such a value: it never claims more than is known. *)
let label_of_text = function
  | "hosts" -> Egress_hosts
  | "allowlist" -> Egress_allowlist
  | _ -> Egress_open

(* For a person: what to change. Names and patterns only, never a value. *)
let sentence = function
  | Model_host_reached { pattern; host } ->
      Printf.sprintf "egress.allow's %s reaches the model API host %s, where any credential would work" pattern host
  | Model_host_other_port { pattern; host } ->
      Printf.sprintf
        "egress.allow's %s names the model API host %s on a port other than 443: the egress proxy refuses it there, \
         since control's credential goes to 443 only; remove the entry"
        pattern host
  | Injection_off -> "control runs with --no-egress-injection: the credential goes into the sandbox"
  | Not_injectable name -> Printf.sprintf "control cannot keep the %s agent's credential out of the sandbox" name
  | No_keepable { keepable; given } ->
      Printf.sprintf
        "the spec gives no credential control can keep out of the sandbox (only %s, as an environment variable%s)"
        (String.concat " or " keepable)
        (match given with
        | [] -> ""
        | given ->
            let how = function As_file -> "as a file" | Control_has_none -> "from a control that has none" in
            let one (var, why) = match why with [] -> var | _ -> var ^ " " ^ String.concat " and " (List.map how why) in
            "; it gives " ^ String.concat ", " (List.map one given))
  | Holds held ->
      Printf.sprintf
        "the sandbox would hold the real %s (only the credential control keeps gets a placeholder): it could send it \
         out through any host it may reach"
        (String.concat ", " (List.sort_uniq compare (List.map fst held)))
  | Unreadable_pattern text -> Printf.sprintf "the egress pattern %S is not one the egress proxy reads" text

let explain r rs = String.concat "; " (List.map sentence (r :: rs))
let why = function Allowlist -> None | Hosts (r, rs) -> Some (explain r rs)
