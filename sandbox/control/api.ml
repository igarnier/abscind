(* The routes. *)

open Context
open Sandbox
open Credentials
open Images
open Volumes
open Container_logs
open Lifecycle
open Http_api
open Agentd
open Streams
open Attach
open Busy
open Suspend
open Transfer

(* The network policy every sandbox of this control at least has (A4), for
   GET /v1/info: "hosts", they reach only the hosts listed in their
   records, through the egress proxy. Each record says its own: "allowlist"
   when, moreover, every model API host it can reach goes through the
   proxy with control's credential (stage b; see Egress.of_spec); "open" for
   sandboxes made before the proxy. A spec can require "allowlist"
   (egress.require). Clients read any value they do not know as "open". *)
let egress = Egress.(label_text Egress_hosts)

let api (ctx : _ ctx) ~conn_sw request body uri segments =
  let meth = Http.Request.meth request in
  (* The sandbox a path is about, if its second segment is the name of one:
     anything else never reaches a podman command line. *)
  let sandbox = match segments with "sandboxes" :: id :: _ -> Spec.Name.of_string id | _ -> None in
  match (meth, segments, sandbox) with
  | `GET, [ "info" ], _ ->
      (* Each image looked at once: two podman commands each. *)
      let seen = Hashtbl.create 4 in
      let exists image = match image_exists ctx image with Ok b -> `Bool b | Error _ -> `Null in
      let image_fields image =
        match Hashtbl.find_opt seen image with
        | Some f -> f
        | None ->
            let f =
              [
                ("image", `String image);
                ("imageExists", exists image);
                ("imageProtocol", match image_protocol ctx image with Ok (Some n) -> `String n | Ok None | Error _ -> `Null);
              ]
            in
            Hashtbl.replace seen image f;
            f
      in
      let agent_fields a = image_fields (agent_image ctx a) in
      respond_json
        (`Assoc
          ([ ("egress", `String egress); ("protocol", `String Protocol.number) ]
          (* The default agent's, as before there was one image per agent. *)
          @ agent_fields Agent.default
          @ [
            ( "proxy",
              `Assoc
                [
                  ("image", `String ctx.proxy_image);
                  ("imageExists", exists ctx.proxy_image);
                  ("protocol", `String Protocol.proxy_number);
                  ( "imageProtocol",
                    match proxy_image_protocol ctx with Ok (Some n) -> `String n | Ok None | Error _ -> `Null );
                ] );
            ( "credentials",
              `List
                (List.filter_map
                   (fun v ->
                     match credential v with
                     | Some x when x <> "" -> Some (`String v)
                     | _ -> None)
                   Agent.credential_vars) );
            ("agents", Models_cache.agents_json ctx.models ~image:agent_fields);
            ("logs", `Assoc [ ("driver", `String log_driver); ("maxSize", `String log_max_size) ]);
          ]))
  | `GET, [ "images" ], _ -> (
      match list_images ctx with
      | Ok l -> respond_json (`Assoc [ ("images", `List l) ])
      | Error e -> respond_error `Internal_server_error e)
  | `GET, [ "sandboxes" ], _ -> (
      let filters = label_filters uri and key = Uri.get_query_param uri "key" in
      let selected s = matches filters s.labels && (key = None || s.key = key) in
      match list_sandboxes ctx with
      | Ok l ->
          respond_json
            (`Assoc [ ("sandboxes", `List (List.map sandbox_json (List.filter selected l))) ])
      | Error e -> respond_error `Internal_server_error e)
  | `GET, [ "volumes" ], _ -> (
      let filters = label_filters uri and key = Uri.get_query_param uri "key" in
      match (list_volumes ctx, list_sandboxes ctx) with
      | Ok vs, Ok sandboxes ->
          let in_use v = List.exists (fun s -> (s.name :> string) = v.v_sandbox) sandboxes in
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
  | `PUT, [ "sandboxes"; key ], _ -> (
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
                | Image_lacks_agent why ->
                    respond_json ~status:`Bad_request
                      (`Assoc [ ("error", `String why); ("reason", `String "image_lacks_agent"); ("why", `String why) ])
                | Egress_refused why ->
                    respond_json ~status:`Bad_request
                      (`Assoc
                        [
                          ("error", `String ("egress.require: not \"allowlist\": " ^ why));
                          ("reason", `String "egress_not_allowlist");
                          ("why", `String why);
                        ])
                | Failed e -> respond_error `Internal_server_error e)))
  | `GET, [ "sandboxes"; _ ], Some name -> respond_sandbox ctx name
  | `GET, [ "sandboxes"; id ], None -> respond_error `Not_found ("no sandbox " ^ id)
  (* Opt-in, apart from the record: each read is a podman exec, up to
     Agentd.status_bound on a hung container. *)
  | `GET, [ "sandboxes"; _; "busy" ], Some name ->
      with_sandbox ctx name (fun s -> respond_json (`Assoc (busy_fields (read_busy ctx s))))
  | `GET, [ "events" ], _ -> (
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
                with Eio.Io _ | Flush_deadline.Stalled | Podman.Hung _ -> raise Websocket.Connection_done ))
  | `GET, [ "sandboxes"; id; "logs" ], name -> (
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
          match Option.fold ~none:(Ok None) ~some:(find_sandbox ctx) name with
          | Ok None -> respond_error `Not_found ("no sandbox " ^ id)
          | Error e -> respond_error `Internal_server_error e
          | Ok (Some { name; _ }) ->
              let follow = query_flag uri "follow" in
              `Expert
                ( streaming_response "text/plain; charset=utf-8",
                  fun _ic oc ->
                    (* A client gone or stalled: as for the events. *)
                    try logs_stream ctx ~name ~follow ~since ~tail oc
                    with Eio.Io _ | Flush_deadline.Stalled -> raise Websocket.Connection_done )))
  | `GET, [ "sandboxes"; _; "export" ], Some name -> export_route ctx ~conn_sw uri name
  | `POST, [ "sandboxes"; _; "suspend" ], Some name -> suspend_route ctx uri name
  | `POST, [ "sandboxes"; _; "resume" ], Some name -> resume_route ctx name
  | `PUT, [ "sandboxes"; _; "import" ], Some name -> import_route ctx uri name body
  | `DELETE, [ "sandboxes"; _; "upstream" ], Some name -> prune_route ctx uri name
  | `GET, [ "sandboxes"; _; "git" ], Some name -> git_route ctx name
  | `GET, [ "sandboxes"; _; "attach" ], Some name ->
      attach_route ctx ~conn_sw request uri name
  | `DELETE, [ "sandboxes"; _ ], name -> (
      (* Idempotent: deleting what is already gone succeeds. A name control
         never gives out is not a sandbox's (S10): 404. *)
      match name with
      | None -> respond_error `Not_found "no such sandbox"
      | Some name ->
          match with_lock ctx name (fun () -> delete_sandbox ~keep_volumes:(query_flag uri "keepVolume") ctx name) with
          | Ok () -> no_content ()
          | Error (`Volumes_untouched e) -> respond_error `Internal_server_error e
          (* Not a 500, which says that no volume was touched. *)
          | Error (`Volumes_left e) ->
              respond_json ~status:`Service_unavailable
                (`Assoc [ ("error", `String e); ("reason", `String "volumes_left") ]))
  (* /v1/sandboxes/NAME/agentd/REST -> agentd's /REST. *)
  | _, "sandboxes" :: _ :: "agentd" :: rest, Some name -> (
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
                                m "%s: an event of agentd's over %d bytes: its stream dropped" (name :> string) max_agentd_event);
                            raise Websocket.Connection_done ))
          | (`GET | `POST | `DELETE), _ -> (
              let body = match meth with `POST -> Some (read_body body) | _ -> None in
              match agentd_call ctx ~port ~token meth target body with
              | status, text ->
                  `Response
                    (Cohttp_eio.Server.respond_string ~status
                       ~headers:(Http.Header.of_list [ ("content-type", "application/json") ])
                       ~body:text ())
              | exception (Eio.Io _ as e) -> respond_error `Bad_gateway (Printexc.to_string e)
              | exception Eio.Buf_read.Buffer_limit_exceeded ->
                  respond_error `Bad_gateway "agentd's answer is over 16 MiB")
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

(* A podman command that hung, on any route. *)
let handle ctx ~conn_sw request body =
  match handle ctx ~conn_sw request body with
  | answer -> answer
  | exception Podman.Hung e ->
      respond_json ~status:`Gateway_timeout (`Assoc [ ("error", `String e); ("reason", `String "podman_timeout") ])
