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

let split_path path =
  String.split_on_char '/' path |> List.filter (fun s -> s <> "")
