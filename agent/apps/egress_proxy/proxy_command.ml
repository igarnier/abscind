open Cmdliner

(* The egress proxy (A4): its own container, outside the sandboxes'
   network namespaces; see Egress_proxy. The policy file is control's, read
   again for each request, the last good one kept when it does not parse. *)
let run ~ready port policy_file private_ok ca_dir =
  Logs.set_reporter (Log_text.reporter ());
  Logs.set_level (Some Logs.Info);
  let last = ref { Egress_proxy.sandboxes = []; deny_addresses = [] } in
  (* What the file's reading left out, and its version, as last reported:
     each is said once, when it appears, not at every request. A sandbox
     left out is a fact for control (a problem on its record); a newer
     format, a fact control logs. *)
  let reported = ref ([], Egress_policy.format_version) in
  let policy_fact fields = print_endline ("ABSCIND_PROBLEM " ^ Yojson.Safe.to_string (`Assoc fields)) in
  let report (r : Egress_policy.read) =
    if (r.dropped, r.version) <> !reported then (
      reported := (r.dropped, r.version);
      if r.version > Egress_policy.format_version then (
        Logs.warn (fun m ->
            m "%s: format %d, newer than this proxy's %d: read as far as known" policy_file r.version
              Egress_policy.format_version);
        policy_fact
          [
            ("kind", `String "egress-policy-newer"); ("version", `Int r.version);
            ("known", `Int Egress_policy.format_version);
          ]);
      List.iter
        (fun (d : Egress_policy.dropped) ->
          Logs.err (fun m ->
              m "%s: %s left out (denied everything): %s" policy_file
                (Option.value d.entry ~default:"an entry without a name") d.reason);
          Option.iter
            (fun name ->
              policy_fact
                [ ("kind", `String "egress-policy-invalid"); ("sandbox", `String name); ("reason", `String d.reason) ])
            d.entry)
        r.dropped)
  in
  let load () =
    (* The policy holds credentials: an error never quotes it (Yojson's
       messages do quote their input). Read per sandbox: an entry that
       cannot be read leaves out its sandbox, not the policy. *)
    (match Yojson.Safe.from_file policy_file with
    | json -> (
        match Egress_policy.read_policy json with
        | Ok r ->
            last := r.policy;
            report r
        | Error _ -> Logs.err (fun m -> m "%s: not a valid policy (keeping the previous one)" policy_file))
    | exception Yojson.Json_error _ ->
        Logs.err (fun m -> m "%s: does not parse (keeping the previous policy)" policy_file)
    | exception Sys_error e -> Logs.err (fun m -> m "%s (keeping the previous policy)" e));
    !last
  in
  ignore (load ());
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let socket =
    Eio.Net.listen ~sw ~reuse_addr:true ~backlog:128 env#net (`Tcp (Eio.Net.Ipaddr.V4.any, port))
  in
  Logs.info (fun m -> m "egress proxy on port %d, policy %s" port policy_file);
  print_endline ready;
  let address_ok = if private_ok then Some (fun _ -> true) else None in
  (* TLS termination (egress stage b): abscind's CA from control, and the
     system's CAs for the real hosts. Without them, a host to terminate is
     refused (502), never tunnelled. *)
  let tls =
    match ca_dir with
    | None -> None
    | Some dir -> (
        (* The system's CAs, read once: an update of them takes a new
           proxy, which control starts whenever the image changes. *)
        match Ca_certs.authenticator () with
        | Error (`Msg e) ->
            Logs.err (fun m -> m "no TLS termination: the system's CAs: %s" e);
            None
        | Ok upstream ->
            Some
              (Egress_proxy.termination ~upstream
                 ~ca:
                   (Egress_proxy.ca_of_files ~cert:(Filename.concat dir "ca.pem")
                      ~key:(Filename.concat dir "ca.key"))))
  in
  (* Facts for control, one JSON line each on stdout (the log is on
     stderr): control follows the proxy's output and turns them into
     problems on the sandboxes' records. *)
  let on_refused sandbox host port reason =
    print_endline
      ("ABSCIND_PROBLEM "
      ^ Yojson.Safe.to_string
          (`Assoc
            ([
               ("kind", `String "egress-refused"); ("sandbox", `String sandbox);
               ("host", `String host); ("port", `Int port);
             ]
            @ match reason with `Not_allowed -> [] | `Terminated_port -> [ ("reason", `String "terminated-port") ])))
  in
  (* What the model API said to the credential control keeps, from the
     API's own calls only (paths under /v1/: an agent's auxiliary
     endpoints may answer otherwise and would make the problem flap). A
     rejection (401) or a quota limit (429) each time (control counts
     repeats); a success once per sandbox after the proxy starts and after
     each of those, so that a problem raised before a restart of the proxy
     clears too. A 403 can be a valid credential not allowed a model or a
     feature, and a 529 an overloaded API: neither is a problem of the
     credential. *)
  let ok = Hashtbl.create 8 in
  let fact fields = print_endline ("ABSCIND_PROBLEM " ^ Yojson.Safe.to_string (`Assoc fields)) in
  let on_answer sandbox ~meth:_ ~path status retry_after =
    if String.starts_with ~prefix:"/v1/" path then
      if status = 401 then (
        Hashtbl.remove ok sandbox;
        fact [ ("kind", `String "model-credential-rejected"); ("sandbox", `String sandbox); ("status", `Int status) ])
      else if status = 429 then (
        Hashtbl.remove ok sandbox;
        fact
          ([ ("kind", `String "model-quota"); ("sandbox", `String sandbox) ]
          @ match retry_after with Some r -> [ ("retryAfter", `String r) ] | None -> []))
      else if status >= 200 && status < 300 && not (Hashtbl.mem ok sandbox) then (
        Hashtbl.replace ok sandbox ();
        fact [ ("kind", `String "model-ok"); ("sandbox", `String sandbox) ])
  in
  Egress_proxy.serve ~net:env#net ~clock:env#clock ~policy:load ?address_ok ~on_refused ~on_answer ?tls socket

let doc =
  "The sandboxes' egress proxy: CONNECT to the hosts on each sandbox's list only. Runs in a container of its \
   own, managed by control."

let term ~ready =
  let port =
    Arg.value (Arg.opt Arg.int 3128 (Arg.info [ "port" ] ~docv:"PORT" ~doc:"The port to listen on, all addresses."))
  in
  let policy =
    Arg.required
      (Arg.opt (Arg.some Arg.file) None
         (Arg.info [ "policy" ] ~docv:"FILE"
            ~doc:"The sandboxes, their credentials and allowed hosts (JSON), written by control."))
  in
  let private_ok =
    Arg.value
      (Arg.flag
         (Arg.info [ "allow-private-addresses" ]
            ~doc:
              "Let allowed names lead to loopback, link-local and private \
               addresses too (refused by default: an allowed name is no \
               reason to reach the host's own network)."))
  in
  let ca =
    Arg.value
      (Arg.opt (Arg.some Arg.dir) None
         (Arg.info [ "ca" ] ~docv:"DIR"
            ~doc:
              "abscind's CA (ca.pem, ca.key, written by control), for the hosts \
               whose TLS the policy says to terminate."))
  in
  Term.(const (run ~ready) $ port $ policy $ private_ok $ ca)
