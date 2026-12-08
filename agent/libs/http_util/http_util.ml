(** Tiny helpers for the [cohttp-eio] HTTP surface. *)

(* No CORS headers: browsers must not let other origins read responses, and
   requests carrying [Authorization] or a JSON body are preflighted, which
   then fails. *)
let json_headers = Http.Header.of_list [ ("content-type", "application/json") ]

let respond_json ~status json =
  Cohttp_eio.Server.respond_string ~status ~headers:json_headers
    ~body:(Yojson.Safe.to_string json ^ "\n") ()

let respond_error ~status ~code ~message =
  respond_json ~status
    (`Assoc
      [
        ( "error",
          `Assoc [ ("code", `String code); ("message", `String message) ] );
      ])

let respond_empty ~status =
  Cohttp_eio.Server.respond_string ~status ~body:"" ()

let respond_text ~status ~body =
  Cohttp_eio.Server.respond_string ~status
    ~headers:(Http.Header.of_list [ ("content-type", "text/plain") ])
    ~body ()

let read_json body =
  try
    let reader = Eio.Buf_read.of_flow ~max_size:(1024 * 1024) body in
    let text = Eio.Buf_read.take_all reader in
    if String.trim text = "" then Ok (`Assoc [])
    else Ok (Yojson.Safe.from_string text)
  with
  | Yojson.Json_error message -> Error ("invalid JSON: " ^ message)
  | Eio.Cancel.Cancelled _ as e -> raise e
  | exn -> Error (Printexc.to_string exn)

let uri request = Uri.of_string (Http.Request.resource request)
let path request = Uri.path (uri request)
let meth request = Http.Request.meth request

let query_param request key = Uri.get_query_param (uri request) key

let query_int request key default =
  match query_param request key with
  | None -> default
  | Some value -> Option.value (int_of_string_opt value) ~default

let header request key = Http.Header.get (Http.Request.headers request) key

(* The headers access is decided on, read the same way by agentd and
   control (7x9tz96c). *)

(* The host a request names, without its port, in lowercase: "[::1]:8787"
   gives "::1", "localhost:8787" "localhost". *)
let host_name request =
  Option.map
    (fun value ->
      let value = String.lowercase_ascii (String.trim value) in
      let until c from =
        match String.index_opt value c with Some i -> String.sub value from (i - from) | None -> value
      in
      if String.starts_with ~prefix:"[" value then until ']' 1 else until ':' 0)
    (header request "host")

(* The token of "Authorization: Bearer <token>", never empty. *)
let bearer_token request =
  let scheme = "bearer " in
  let n = String.length scheme in
  match header request "authorization" with
  | Some v when String.length v > n && String.lowercase_ascii (String.sub v 0 n) = scheme -> (
      match String.trim (String.sub v n (String.length v - n)) with "" -> None | token -> Some token)
  | _ -> None

(* The content type without its parameters, in lowercase. *)
let media_type request =
  Option.map
    (fun v -> String.lowercase_ascii (String.trim (List.hd (String.split_on_char ';' v))))
    (header request "content-type")

let split_path path =
  String.split_on_char '/' path |> List.filter (fun s -> s <> "")
