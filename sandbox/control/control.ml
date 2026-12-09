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
   name derives from the key, which makes creation idempotent.

   Here: the options, the start (the state directory, the CA, the proxy) and
   what runs beside the requests. The rest, each module using only those
   before it:
   - Models_cache (the agents' model lists; a library of its own, which
     Context holds);
   - Helpers, Context (what every part is given), Podman;
   - Changes (for the event streams), Problems, Sandbox (the record), Credentials, Images, Volumes;
   - Policy, Container_logs, Proxy: the egress proxy's side;
   - Models_fetch (asking for those lists), Lifecycle (creating and deleting);
   - Http_api, Agentd, Streams, Attach, Busy, Suspend, Transfer: what the
     routes do;
   - Api: the routes. *)

open Cmdliner
open Helpers
open Context
open Problems
open Sandbox
open Credentials
open Policy
open Container_logs
open Proxy
open Api

let proxy_image_default = "localhost/abscind-proxy:latest"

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

let run port socket_path state_dir images proxy_image token_file max_import max_export podman_deadline transfer_deadline transfer_idle injection =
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
      if Spec.is_sandbox_name name && Sys.is_directory dir then Files.remove_temporaries dir)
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
  (* The agents' model lists: none without an HTTPS client (aliases only). *)
  let https = Models_fetch.https_client (Eio.Stdenv.net env) in
  let models =
    Models_cache.make ~sw ~clock:(Eio.Stdenv.clock env)
      ~fetch:
        (match https with
        | Ok client -> Models_fetch.fetch_models ~client ~clock:(Eio.Stdenv.clock env)
        | Error _ -> fun _ -> Error "no HTTPS client")
  in
  let ctx =
    {
      mgr = Eio.Stdenv.process_mgr env;
      clock = Eio.Stdenv.clock env;
      client = Cohttp_eio.Client.make ~https:None (Eio.Stdenv.net env);
      state_dir;
      images;
      proxy_image;
      token;
      max_import;
      max_export;
      podman_deadline;
      transfer_deadline;
      transfer_idle;
      fs = (Eio.Stdenv.fs env :> Eio.Fs.dir_ty Eio.Path.t);
      injection;
      locks = Locks.create ();
      creating = Hashtbl.create 16;
      models;
      podman_run_root = None;
      proxy_dns_not_set = None;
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
                  (List.length affected) (String.concat ", " (affected :> string list)));
        ca_made := false
  in
  ensure_ca ();
  Logs.info (fun m -> m "containers' logs: %s, at most %s each" log_driver log_max_size);
  (* A Podman that hangs (said in the log) does not keep control from serving. *)
  (try old_log_drivers ctx with Podman.Hung _ -> ());
  (* The egress proxy, started now and checked every minute, its policy
     rewritten (this machine's addresses change); while it is down, every
     sandbox behind it has a "proxy-down" problem, and while it runs but
     cannot resolve names, a "proxy-dns" one. Refused hosts are forgotten an
     hour after their last refusal. *)
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let clear kind = clear_problems_everywhere (fun p -> p.kind = kind) in
      (* On every sandbox behind the proxy, listed now. *)
      let raise_all ~kind ?detail message =
        match list_sandboxes ctx with
        | Ok l ->
            List.iter
              (fun s ->
                if s.sandbox_egress <> Egress_open && s.state <> Deleting then
                  raise_problem s.name ~kind ~key:kind ?detail message)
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
      let down e =
        Logs.err (fun m -> m "egress proxy: %s" e);
        let first_line = match String.split_on_char '\n' e with l :: _ -> l | [] -> e in
        (* Goes into each record's problem, which people read. *)
        let reason = Log_text.shown first_line in
        (* A proxy that does not run resolves nothing, and is on no network: one
           problem. *)
        dns := Proxy_dns.initial;
        clear "proxy-dns";
        clear "proxy-detached";
        raise_all ~kind:"proxy-down"
          (Printf.sprintf
             "abscind's egress proxy is not running (%s): this sandbox can reach no host, the model \
              API included. Control retries every minute; check control's log if it lasts."
             reason)
      in
      let pass () =
        ensure_ca ();
        (* Before the proxy, and whatever it does. *)
        check_ca ();
        let running () =
          Result.iter_error (fun e -> Logs.warn (fun m -> m "%s" e)) (write_policy ctx);
          clear "proxy-down";
          check_dns ();
          (* Last: one that hangs ends the pass. *)
          attach_missing ctx
        in
        (match ensure_proxy ctx with
        | Ok () -> running ()
        (* The sandboxes have the proxy that runs, and only new ones fail,
           with this error. *)
        | Error (`Image e) when proxy_running ctx ->
            Logs.err (fun m -> m "egress proxy: the one that runs is kept, and no sandbox can be created: %s" e);
            running ()
        | Error (`Image e | `Down e) -> down e);
        let hour_ago = Unix.gettimeofday () -. 3600. in
        clear_problems_everywhere (fun p ->
            (p.kind = "egress-refused" || p.kind = "egress-refused-more") && p.last < hour_ago)
      in
      let rec loop () =
        (* A Podman that hangs ends the pass, not control, whose main switch
           this fiber is of. Whether the proxy runs is then known only if its
           start had begun: control was replacing it. Listing the sandboxes, to
           say so on them, can hang too: the next pass says it. *)
        (try pass ()
         with Podman.Hung e -> if proxy_unfinished ctx then ( try down e with Podman.Hung _ -> ()));
        (* A first failed lookup is confirmed, or not, sooner. coalesce goes by
           the count of "proxy-dns", which grows at each failed lookup (README):
           tell it before these times change. *)
        Eio.Time.sleep ctx.clock (if Proxy_dns.confirm_soon !dns then 10.0 else 60.0);
        loop ()
      in
      loop ());
  (* The agents' model lists, now and when due. *)
  (match https with
  | Error e -> Logs.warn (fun m -> m "models: no HTTPS client (%s): offering aliases only" e)
  | Ok _ ->
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let rec loop () =
            Models_cache.refresh ctx.models;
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
  (* The token only to a terminal (23t17pky). Never into the journal (a
     systemd service), which others may read (the systemd-journal and adm
     groups), nor into a file or pipe stdout is redirected to, whose mode we
     don't choose. *)
  if not (Unix.isatty Unix.stdout) then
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

(* AGENT=IMAGE. Without the agent, as before there was one image per agent, it
   is a mistake: which one was meant is not known. *)
let agent_image =
  let parse s =
    let agent, image =
      match String.index_opt s '=' with
      | Some i -> (String.sub s 0 i, String.sub s (i + 1) (String.length s - i - 1))
      | None -> ("", s)
    in
    if Agent.find agent = None then
      Error (`Msg (Printf.sprintf "%S is not AGENT=IMAGE, with one of the agents %s" s (String.concat ", " Agent.names)))
    else if not (Spec.valid_image image) then Error (`Msg (Printf.sprintf "%S is not an image reference" image))
    else Ok (agent, image)
  in
  Arg.conv ~docv:"AGENT=IMAGE" (parse, fun ppf (a, i) -> Format.fprintf ppf "%s=%s" a i)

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
  let images =
    let given =
      Arg.(
        value & opt_all agent_image []
        & info [ "image" ] ~docv:"AGENT=IMAGE"
            ~doc:
              "An agent's default image, for the specs that name none. Repeatable, once per agent. By default, those \
               the pipeline builds: localhost/abscind-agent-claude:latest, also for the mock agent, and \
               localhost/abscind-agent-vibe:latest.")
    in
    let once l =
      match List.find_opt (fun (a, _) -> List.length (List.filter (fun (b, _) -> a = b) l) > 1) l with
      | Some (a, _) -> Error (`Msg (Printf.sprintf "--image given more than once for %s" a))
      | None -> Ok l
    in
    Term.(term_result ~usage:true (const once $ given))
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
  let podman_deadline =
    Arg.(
      value & opt positive_seconds 120.0
      & info [ "podman-deadline" ] ~docv:"SECONDS"
          ~doc:
            "What a podman command may take before control ends it and answers 504 (podman_timeout): those that \
             create, delete, suspend, resume and list, not a transfer's (see --transfer-deadline).")
  in
  let transfer_deadline =
    Arg.(
      value & opt positive_seconds 120.0
      & info [ "transfer-deadline" ] ~docv:"SECONDS"
          ~doc:
            "What an export, an import or a deletion of upstream refs may spend in the sandbox (git, the bundle's \
             copies), holding its lock; also what reading its git state may, without the lock.")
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
            const run $ port $ socket $ state_dir $ images $ proxy_image $ token_file $ max_import $ max_export $ podman_deadline $ transfer_deadline $ transfer_idle
            $ injection)))
