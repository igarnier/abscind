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
open Models_cache
open Lifecycle
open Http_api
open Agentd
open Streams
open Attach
open Busy
open Suspend
open Transfer

let image_default = "localhost/abscind-agent:latest"
let proxy_image_default = "localhost/abscind-proxy:latest"

(* The network policy every sandbox of this control at least has (A4), for
   GET /v1/info: "hosts", they reach only the hosts listed in their
   records, through the egress proxy. Each record says its own: "allowlist"
   when, moreover, every model API host it can reach goes through the
   proxy with control's credential (stage b; see Egress.of_spec); "open" for
   sandboxes made before the proxy. A spec can require "allowlist"
   (egress.require). Clients read any value they do not know as "open". *)
let egress = "hosts"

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
      let clear kind = clear_problems_everywhere ctx (fun p -> p.kind = kind) in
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
        clear_problems_everywhere ctx (fun p ->
            (p.kind = "egress-refused" || p.kind = "egress-refused-more") && p.last < hour_ago);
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
