(* Where the sandboxes' part in the egress proxy is kept, and the policy file
   control writes from it. *)

open Helpers
open Context
open Problems
open Sandbox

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

let proxy_port = 3128
let proxy_alias = "egress-proxy"
let proxy_id ctx = String.sub (Spec.hex_digest ("proxy\000" ^ ctx.state_dir)) 0 12
let proxy_name ctx = "abscind-proxy-" ^ proxy_id ctx
let proxy_out_network ctx = proxy_name ctx
let sandbox_network (name : Spec.Name.t) = (name :> string) ^ "-net"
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
let proxy_secret (name : Spec.Name.t) var = (name :> string) ^ "-proxy-" ^ var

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
let policy_entry ctx (name : Spec.Name.t) =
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
      let s = { Egress_policy.name = (name :> string); token = String.trim token; allow; terminate; credential } in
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
  match Sys.readdir ctx.state_dir |> Array.to_list |> List.sort compare |> List.filter_map Spec.Name.of_string with
  | exception ((Unix.Unix_error _ | Sys_error _) as e) -> Error ("egress policy: " ^ Files.message e)
  | names -> (
      let stale reason =
        Logs.err (fun m ->
            m "egress policy not written (the previous one still applies; retried each minute): %s" reason);
        List.iter
          (fun name ->
            raise_problem name ~kind:"egress-policy-stale" ~key:"egress-policy-stale"
              ~detail:[ ("reason", `String reason) ]
              "Control could not write the egress proxy's policy, so the proxy still applies the previous \
               one: a sandbox created since is denied everything, and one deleted since is still admitted. \
               Control retries every minute; its log says why.")
          names;
        Error ("egress policy: " ^ reason)
      in
      let sandboxes =
        List.filter_map
          (fun (name : Spec.Name.t) ->
            match policy_entry ctx name with
            | Ok entry ->
                clear_problems name (fun p -> p.kind = "egress-policy-invalid");
                entry
            | Error `Token_lost ->
                Logs.warn (fun m -> m "%s: its proxy token is empty; left out of the egress policy" (name :> string));
                raise_problem name ~kind:"proxy-token-lost" ~key:"proxy-token-lost"
                  "Control's copy of this sandbox's proxy token is empty (a file a crash emptied), so the \
                   egress proxy refuses all its traffic. Recreate the sandbox: DELETE with keepVolume=1 (a plain \
                   DELETE also removes its volumes, the workspace among them), then PUT.";
                None
            | Error (`Invalid reason) ->
                Logs.err (fun m -> m "%s: left out of the egress policy (denied everything): %s" (name :> string) reason);
                raise_problem name ~kind:"egress-policy-invalid" ~key:"egress-policy-invalid"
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
                      List.iter (fun name -> clear_problems name (fun p -> p.kind = "egress-policy-stale")) names;
                      Ok ()))))
