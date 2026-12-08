(* The model credentials control holds, and what it does with a spec's. *)

open Context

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
