(* The WebSocket to a relay-mode sandbox's agentd. *)

open Helpers
open Context
open Sandbox
open Http_api

(* --- Attach (relay mode) ---------------------------------------------------

   GET /v1/sandboxes/ID/attach?epoch=N[&after=SEQ][&channel=C]: a
   WebSocket to a relay-mode sandbox's agentd, one text message per frame
   in each direction (A2: hello, then {"seq", "msg"}, then exit).

   We reach agentd with [podman exec -i ID agentd attach]: a process in the
   container that connects to agentd's socket there (which never leaves
   the container) and copies it to its stdin/stdout, which Podman carries
   to us, also through podman machine's VM. agent/apps/agentd says why this
   rather than a mounted socket or agentd's own stdio. agentd's answer to
   the first line is read before the upgrade, so that its refusals (409 for
   a stale epoch) are HTTP statuses. *)

let attach_line ~token ~epoch ~after ~channel =
  Yojson.Safe.to_string
    (`Assoc
      [
        ( "attach",
          `Assoc
            ([ ("token", `String token); ("epoch", `Int epoch) ]
            @ (match after with Some a -> [ ("after", `Int a) ] | None -> [])
            @ match channel with Some c -> [ ("channel", `String c) ] | None -> []) );
      ])
  ^ "\n"

(* Starts the exec and reads agentd's first line: the hello, or a refusal
   (status, message). *)
let open_attach (ctx : _ ctx) ~sw ~(name : Spec.Name.t) ~token ~epoch ~after ~channel =
  let in_r, in_w = Eio.Process.pipe ~sw ctx.mgr in
  let out_r, out_w = Eio.Process.pipe ~sw ctx.mgr in
  let err = Buffer.create 256 in
  let proc =
    Eio.Process.spawn ~sw ctx.mgr ~stdin:in_r ~stdout:out_w ~stderr:(Eio.Flow.buffer_sink err)
      [ "podman"; "exec"; "-i"; (name :> string); "agentd"; "attach" ]
  in
  Eio.Flow.close in_r;
  Eio.Flow.close out_w;
  let reader = Eio.Buf_read.of_flow ~max_size:(64 * 1024 * 1024) out_r in
  let kill () = try Eio.Process.signal proc Sys.sigkill with Eio.Cancel.Cancelled _ as e -> raise e | _ -> () in
  let first =
    try
      Eio.Flow.copy_string (attach_line ~token ~epoch ~after ~channel) in_w;
      Eio.Time.with_timeout_exn ctx.clock 15.0 (fun () -> Ok (Eio.Buf_read.line reader))
    with
    | Eio.Time.Timeout -> Error (`Gateway_timeout, "agentd did not answer")
    | End_of_file | Eio.Io _ ->
        Error (`Bad_gateway, "agentd attach failed: " ^ String.trim (Buffer.contents err))
  in
  match first with
  | Error e ->
      kill ();
      Error e
  | Ok line -> (
      match Yojson.Safe.from_string line with
      | `Assoc (("hello", _) :: _) -> Ok (line, reader, in_w, kill)
      | `Assoc [ ("error", e) ] ->
          kill ();
          let status = match member "status" e with Some (`Int n) -> n | _ -> 502 in
          let message = Option.value (string_member "message" e) ~default:"refused" in
          Error (Http.Status.of_int status, message)
      | _ | (exception Yojson.Json_error _) ->
          kill ();
          Error (`Bad_gateway, "agentd answered: " ^ line))

(* Frames both ways until either side ends. *)
let pump_attach ~ws ~reader ~to_agentd ~hello =
  let from_agentd () =
    Websocket.send_text ws hello;
    (try
       while true do
         Websocket.send_text ws (Eio.Buf_read.line reader)
       done
     with End_of_file | Eio.Io _ -> ());
    (* The channel ended (the agent exited, after its exit frame), or
       another attach took over. *)
    Websocket.close ws ~code:1000 ~reason:"channel closed"
  in
  let from_host () =
    let rec loop () =
      match Websocket.receive ws with
      | Ok (Websocket.Text t) when not (String.contains t '\n') ->
          Eio.Flow.copy_string (t ^ "\n") to_agentd;
          loop ()
      | Ok (Websocket.Text _) -> Websocket.close ws ~code:1003 ~reason:"one frame per message, no newline"
      | Ok (Websocket.Binary _) -> Websocket.close ws ~code:1003 ~reason:"text messages only"
      | Error _ -> ()
    in
    loop ()
  in
  try Eio.Fiber.first from_agentd from_host
  with Websocket.Closed | Websocket.Write_stalled | Eio.Io _ | End_of_file -> ()

let attach_route (ctx : _ ctx) ~conn_sw request uri (name : Spec.Name.t) =
  let int_param k =
    match Uri.get_query_param uri k with
    | None -> Ok None
    | Some v -> (
        match int_of_string_opt v with Some n when n >= 0 -> Ok (Some n) | _ -> Error k)
  in
  let channel = Uri.get_query_param uri "channel" in
  match (int_param "epoch", int_param "after") with
  | Error k, _ | _, Error k -> respond_error `Bad_request ("invalid " ^ k)
  | Ok None, _ -> respond_error `Bad_request "epoch is required"
  | _ when (match channel with Some c -> not (Spec.valid_key c) | None -> false) ->
      respond_error `Bad_request "invalid channel"
  | Ok (Some epoch), Ok after -> (
      let refuse status message sandbox =
        respond_json ~status
          (`Assoc [ ("error", `String message); ("sandbox", match sandbox with Some s -> sandbox_json s | None -> `Null) ])
      in
      match find_sandbox ctx name with
      | Error e -> respond_error `Internal_server_error e
      | Ok None -> respond_error `Not_found ("no sandbox " ^ (name :> string))
      | Ok (Some s) when s.mode <> Relay -> refuse `Conflict "the sandbox is not in relay mode" (Some s)
      | Ok (Some ({ suspended = Some how; _ } as s)) ->
          respond_json ~status:`Conflict
            (`Assoc
              [
                ("error", `String ("the sandbox is suspended (" ^ suspension_text how ^ "): resume it first"));
                ("reason", `String "suspended"); ("sandbox", sandbox_json s);
              ])
      | Ok (Some s) when s.state <> Running -> refuse `Conflict ("the sandbox is " ^ state_text s.state) (Some s)
      | Ok (Some s) when not (Websocket.is_upgrade request) ->
          refuse `Upgrade_required "attach is a WebSocket" (Some s)
      | Ok (Some s) -> (
          match Websocket.handshake request with
          | Error (status, message) ->
              `Response
                (Cohttp_eio.Server.respond_string ~status
                   ~headers:(Http.Header.of_list (Websocket.refusal_headers status))
                   ~body:message ())
          | Ok upgrade -> (
              match read_token ctx name with
              | Error e -> respond_error `Internal_server_error e
              | Ok token -> (
                  match open_attach ctx ~sw:conn_sw ~name ~token ~epoch ~after ~channel with
                  | Error (status, message) -> refuse status message (Some s)
                  | Ok (hello, reader, to_agentd, kill) ->
                      `Expert
                        ( upgrade,
                          fun ic oc ->
                            let ws = Websocket.create ~clock:ctx.clock Websocket.Server ic oc in
                            Fun.protect ~finally:kill (fun () ->
                                pump_attach ~ws ~reader ~to_agentd ~hello);
                            raise Websocket.Connection_done )))))
