(* What control asks of a sandbox's agentd: requests and event streams (http
   mode), and whether a turn is in progress (relay mode). *)

open Helpers
open Context
open Podman
open Sandbox

(* --- Proxy to agentd ----------------------------------------------------- *)

let agentd_target ctx (name : Spec.Name.t) =
  let ( let* ) = Result.bind in
  let* s = find_sandbox ctx name in
  let* port =
    match s with
    | Some { mode = Relay; _ } ->
        Error (Printf.sprintf "sandbox %s is in relay mode: attach with GET /v1/sandboxes/%s/attach" (name :> string) (name :> string))
    | Some { state = Running; port = Some p; _ } -> Ok p
    | Some s -> Error (Printf.sprintf "sandbox %s is %s" (name :> string) (state_text s.state))
    | None -> Error ("no sandbox " ^ (name :> string))
  in
  let* token = read_token ctx name in
  Ok (port, token)

let agentd_headers ?last_event_id token =
  Http.Header.of_list
    ([ ("authorization", "Bearer " ^ token); ("content-type", "application/json") ]
    @ match last_event_id with Some id -> [ ("last-event-id", id) ] | None -> [])

let agentd_uri port resource =
  Uri.of_string (Printf.sprintf "http://127.0.0.1:%d%s" port resource)

(* A plain request: the whole response, read at once. *)
let agentd_call ctx ~port ~token meth resource body =
  Eio.Switch.run @@ fun sw ->
  let response, response_body =
    Cohttp_eio.Client.call ctx.client ~sw ~headers:(agentd_headers token)
      ?body:(Option.map Cohttp_eio.Body.of_string body)
      meth (agentd_uri port resource)
  in
  let text = Eio.Buf_read.(of_flow ~max_size:(16 * 1024 * 1024) response_body |> take_all) in
  (Http.Response.status response, text)

(* agentd's event stream, proxied (C3): agentd is asked first, so that its
   status reaches the client, and the copy is chunked, so that a stream
   that ends ends for the client too, on a connection it can reuse.

   The call runs in a fiber of the client connection's switch, under a
   switch of its own, which holds agentd's connection and ends (closing
   it) when [release] is called or the body has been read:
   - not 200, or 200 but not an event stream: the body is read whole in
     the fiber, and its switch ends before the answer is used;
   - the stream ended (agentd's EOF or error), the event over its bound,
     the client gone or stalled: [copy_agentd_events] returns or raises,
     and its caller's [Fun.protect] calls [release];
   - the client connection's switch ending first (the response never
     started): the fiber is cancelled with it. *)
type agentd_events =
  | Plain of Http.Status.t * string * string  (** Status, content-type, body. *)
  | Events of Eio.Buf_read.t * (unit -> unit)  (** The stream, and its release. *)

(* An event's bound, from its first line to its blank line. *)
let max_agentd_event = 16 * 1024 * 1024

let agentd_events ctx ~conn_sw ~port ~token ?last_event_id resource =
  let answer, set_answer = Eio.Promise.create () in
  let released, release = Eio.Promise.create () in
  let release () = ignore (Eio.Promise.try_resolve release ()) in
  Eio.Fiber.fork ~sw:conn_sw (fun () ->
      try
        Eio.Switch.run @@ fun sw ->
        let response, body =
          Cohttp_eio.Client.call ctx.client ~sw ~headers:(agentd_headers ?last_event_id token) `GET
            (agentd_uri port resource)
        in
        let content_type =
          Option.value (Http.Header.get (Http.Response.headers response) "content-type") ~default:"application/json"
        in
        let event_stream =
          String.starts_with ~prefix:"text/event-stream" (String.lowercase_ascii (String.trim content_type))
        in
        let status = Http.Response.status response in
        if status = `OK && event_stream then (
          let reader = Eio.Buf_read.of_flow ~max_size:max_agentd_event body in
          ignore (Eio.Promise.try_resolve set_answer (Ok (Events (reader, release))));
          Eio.Promise.await released)
        else
          let text = Eio.Buf_read.(of_flow ~max_size:(16 * 1024 * 1024) body |> take_all) in
          ignore (Eio.Promise.try_resolve set_answer (Ok (Plain (status, content_type, text))))
      with
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e -> ignore (Eio.Promise.try_resolve set_answer (Error (Printexc.to_string e))));
  Eio.Promise.await answer

exception Event_too_long

(* The copy: each event, up to its blank line, as one chunk, under a
   progress deadline (Flush_deadline: a client gone or stalled raises).
   agentd's stream ending, at EOF or on an error, ends the chunks: the
   client sees a complete response and reconnects with Last-Event-ID; an
   unfinished event is dropped. An event over its bound raises
   [Event_too_long], with no terminal chunk: a cut stream is not complete. *)
let copy_agentd_events ctx ~(name : Spec.Name.t) reader oc =
  let oc = Flush_deadline.create oc in
  let event = Buffer.create 1024 in
  let rec loop () =
    match Eio.Buf_read.line reader with
    | exception End_of_file -> ()
    | exception Eio.Buf_read.Buffer_limit_exceeded -> raise Event_too_long
    | exception (Eio.Io _ as e) ->
        Logs.info (fun m ->
            m "%s: agentd's event stream failed: %s" (name :> string) (Log_text.shown ~max:500 (Printexc.to_string e)))
    | line when Buffer.length event + String.length line + 1 > max_agentd_event -> raise Event_too_long
    | line ->
        Buffer.add_string event line;
        Buffer.add_char event '\n';
        if line = "" then (
          let text = Buffer.contents event in
          Buffer.clear event;
          Flush_deadline.string oc (Printf.sprintf "%x\r\n" (String.length text));
          Flush_deadline.string oc text;
          Flush_deadline.string oc "\r\n";
          Flush_deadline.flush ~clock:ctx.clock ~idle:30.0 oc);
        loop ()
  in
  loop ();
  Flush_deadline.string oc "0\r\n\r\n";
  Flush_deadline.flush ~clock:ctx.clock ~idle:30.0 oc

(* How long agentd may take to answer a status read of its own. *)
let status_bound = 5.0

(* agentd's status (relay mode): whether a turn is in progress, by
   [deadline] on control's side, and in the container as for the transfers. *)
let turn_in_progress (ctx : _ ctx) ~deadline (name : Spec.Name.t) =
  match read_token ctx name with
  | Error e -> Error (`Agentd e)
  | Ok token -> (
      let line = Yojson.Safe.to_string (`Assoc [ ("status", `Assoc [ ("token", `String token) ]) ]) ^ "\n" in
      let read () =
        Result.map_error
          (fun e -> `Agentd ("agentd's status: " ^ e))
          (podman ctx ~stdin:line
             [ "exec"; "-i"; (name :> string); "timeout"; "-s"; "KILL"; seconds_left ctx ~deadline; "agentd"; "attach" ])
      in
      match by ctx ~deadline read with
      | Error _ as e -> e
      | Ok out -> (
          match Yojson.Safe.from_string (String.trim out) with
          | json -> (
              match Option.bind (member "status" json) (member "turnInProgress") with
              | Some (`Bool b) -> Ok b
              | _ -> Error (`Agentd ("agentd's status: " ^ String.trim out)))
          | exception Yojson.Json_error _ -> Error (`Agentd ("agentd's status: " ^ String.trim out))))
