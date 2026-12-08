(* Control's HTTP, whatever the route: the answers' form, who may ask, and
   what a request says. *)

open Context
open Sandbox

(* --- HTTP server ---------------------------------------------------------- *)

let respond_json ?(status = `OK) json =
  `Response
    (Cohttp_eio.Server.respond_string ~status
       ~headers:(Http.Header.of_list [ ("content-type", "application/json") ])
       ~body:(Yojson.Safe.to_string json ^ "\n") ())

let respond_error status message = respond_json ~status (`Assoc [ ("error", `String message) ])
let no_content () = `Response (Cohttp_eio.Server.respond_string ~status:`No_content ~body:"" ())

(* --- The sandbox a route is about ---------------------------------------- *)

let with_sandbox ctx (name : Spec.Name.t) f =
  match find_sandbox ctx name with
  | Error e -> respond_error `Internal_server_error e
  | Ok None -> respond_error `Not_found ("no sandbox " ^ (name :> string))
  | Ok (Some s) -> f s

let conflict ~reason message s =
  respond_json ~status:`Conflict
    (`Assoc [ ("error", `String message); ("reason", `String reason); ("sandbox", sandbox_json s) ])

let not_running s = conflict ~reason:"not_running" ("the sandbox is " ^ state_text s.state) s
let with_running ctx name f = with_sandbox ctx name (fun s -> if s.state = Running then f s else not_running s)
let respond_sandbox ctx name = with_sandbox ctx name (fun s -> respond_json (sandbox_json s))

let header request key = Http.Header.get (Http.Request.headers request) key

let host_allowed request =
  match Http_util.host_name request with
  | Some name -> List.mem name [ "127.0.0.1"; "localhost"; "::1" ]
  | None -> false

let authorized ctx request =
  match Http_util.bearer_token request with Some t -> Eqaf.equal t ctx.token | None -> false

(* Where a browser says a request comes from (S4a), for the WebSocket
   upgrade, which no CORS check covers: refused when Sec-Fetch-Site says
   another site (same-origin, or none on a GET or HEAD, is control's own)
   or the Origin isn't control's own (this request's Host, already checked
   by host_allowed: another port is another origin). Clients that send
   neither header, as non-browser ones do, are not affected. A browser
   cannot set Authorization on a WebSocket, so this is belt and braces
   since S4b. "http://" holds because control serves plain HTTP on
   loopback names only (host_allowed): a TLS front would need this
   revisited. *)
let own_origin request =
  Option.map (fun h -> "http://" ^ String.lowercase_ascii h) (header request "host")

let fetch_site request = Option.map String.lowercase_ascii (header request "sec-fetch-site")

let origin request = Option.map String.lowercase_ascii (header request "origin")

let from_elsewhere request =
  (match (fetch_site request, Http.Request.meth request) with
   | Some "same-origin", _ | Some "none", (`GET | `HEAD) -> false
   | Some _, _ -> true
   | None, _ -> false)
  || match origin request with Some o -> Some o <> own_origin request | None -> false

let json_body request = Http_util.media_type request = Some "application/json"

let bundle_body request =
  match Http_util.media_type request with
  | Some ("application/x-git-bundle" | "application/octet-stream") -> true
  | _ -> false

let read_body body = Eio.Buf_read.(of_flow ~max_size:(4 * 1024 * 1024) body |> take_all)

let query_flag uri key =
  match Uri.get_query_param uri key with Some ("1" | "true") -> true | _ -> false

(* ?label=k=v, repeated: all must match. *)
let label_filters uri =
  List.concat_map
    (fun (k, vs) ->
      if k <> "label" then []
      else
        List.map
          (fun v ->
            match String.index_opt v '=' with
            | Some i -> (String.sub v 0 i, Some (String.sub v (i + 1) (String.length v - i - 1)))
            | None -> (v, None))
          vs)
    (Uri.query uri)

let matches filters labels =
  List.for_all
    (fun (k, v) ->
      match (List.assoc_opt k labels, v) with
      | Some _, None -> true
      | Some x, Some v -> x = v
      | None, _ -> false)
    filters
