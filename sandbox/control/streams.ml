(* The answers that stream: the sandboxes' events, and a container's logs. *)

open Helpers
open Context
open Sandbox

(* --- Events and logs ------------------------------------------------------ *)

(* Streamed responses are chunked, so that one that ends (logs without
   follow) ends for the client too, on a connection that stays usable. *)
let streaming_response content_type =
  Http.Response.make ~status:`OK
    ~headers:
      (Http.Header.of_list
         [
           ("content-type", content_type);
           ("cache-control", "no-cache");
           ("transfer-encoding", "chunked");
         ])
    ()

let write_chunk oc s =
  if s <> "" then (
    Eio.Buf_write.string oc (Printf.sprintf "%x\r\n" (String.length s));
    Eio.Buf_write.string oc s;
    Eio.Buf_write.string oc "\r\n";
    Eio.Buf_write.flush oc)

let end_chunks oc =
  Eio.Buf_write.string oc "0\r\n\r\n";
  Eio.Buf_write.flush oc

(* GET /v1/events: Podman's container events for our sandboxes, as SSE.

   An event's id is Podman's time for it, in nanoseconds, so a stream
   resumes from Podman's own journal (podman events --since), across
   restarts of control too, without gaps as long as Podman keeps them.
   Each event carries the sandbox's record as it is when the event is
   sent, not when it happened: a replayed event never shows a state older
   than one already seen, and a client only has to apply the last record
   it got for each sandbox. A sandbox that is gone reads as "deleted".

   Every stream starts with the record of every sandbox there is (a
   snapshot, ended by a "synced" event), then follows, from the client's
   Last-Event-ID or from now: one request gives the whole state and its
   changes, and a resumed stream also gets the changes Podman has no
   event for. *)

(* The Podman statuses that change a sandbox's state; the others (exec,
   mount, cleanup, health_status…) do not. *)
let state_events = [ "create"; "start"; "died"; "pause"; "unpause"; "remove" ]

let nanos_of_time t = Printf.sprintf "%.0f" (Float.round (t *. 1e9))

(* "1795094963761764497" -> "1795094963.761764497", for --since. *)
let since_of_nanos n =
  let l = String.length n in
  if l <= 9 then "0." ^ String.make (9 - l) '0' ^ n
  else String.sub n 0 (l - 9) ^ "." ^ String.sub n (l - 9) 9

let valid_nanos s =
  s <> "" && String.length s <= 20 && String.for_all (function '0' .. '9' -> true | _ -> false) s

(* What remains of a deleted sandbox: what its event says. *)
let deleted_json ~name labels =
  let ours k = List.assoc_opt k labels in
  `Assoc
    [
      ("id", `String name);
      ("key", match ours "abscind.key" with Some k -> `String k | None -> `Null);
      ("agent", match ours "abscind.agent" with Some a -> `String a | None -> `Null);
      ( "labels",
        `Assoc
          (List.filter_map
             (fun (k, v) -> if Spec.reserved_label k then None else Some (k, `String v))
             (List.sort compare labels)) );
      ("state", `String "deleted");
      ("problems", `List []);
    ]

(* [selected key labels]: the client's filters, on its own labels. *)
let events_stream (ctx : _ ctx) ~selected ~last_event_id oc =
  (* An event as one chunk, with no lock and nothing protected (yayq552c):
     the chunk goes into [oc] whole, since [Buf_write.string] never yields
     (flush_deadline.ml), and only the flush waits, cancellably and under a
     progress deadline. Three fibers write events: [podman_events],
     [control_changes] and [keepalive], all under the [Fiber.any] at the
     end, after the snapshot and "synced", written before it starts. The
     first failure (the client gone, a stall, a cancellation) leaves that
     [Fiber.any], which cancels the other two, and the stream ends: nothing
     writes to [oc] after it, so it needs no broken flag. *)
  (* The raw writer is shadowed: everything goes through the counted one
     (Flush_deadline.t). *)
  let oc = Flush_deadline.create oc in
  let write_event text =
    if text <> "" then (
      Flush_deadline.string oc (Printf.sprintf "%x\r\n" (String.length text));
      Flush_deadline.string oc text;
      Flush_deadline.string oc "\r\n";
      Flush_deadline.flush ~clock:ctx.clock ~idle:30.0 oc)
  in
  let send ~id ~event ~time record_json =
    let data =
      `Assoc [ ("event", `String event); ("time", `String time); ("sandbox", record_json) ]
    in
    write_event (Printf.sprintf "id: %s\ndata: %s\n\n" id (Yojson.Safe.to_string data))
  in
  let now () = iso8601 (Unix.gettimeofday ()) in
  (* Digit strings: longer is larger, else compare as text. *)
  let later a b = (String.length a, a) > (String.length b, b) in
  (* Where Podman's events start: the client's resume point, or now. *)
  let resume =
    match last_event_id with Some n -> n | None -> nanos_of_time (Unix.gettimeofday ())
  in
  (* The latest Podman event seen: every id sent, so that a client never
     resumes from earlier than an event it got. *)
  let last = ref resume in
  (* Send NAME's current record, or [gone ()] if it has none. *)
  let send_current ~event ~time ~gone name =
    let record =
      match find_sandbox ctx name with
      | Ok (Some s) -> Some (s.key, s.labels, sandbox_json s)
      | Ok None -> gone ()
      | Error e ->
          Logs.warn (fun m -> m "events: %s" e);
          None
    in
    match record with
    | Some (key, labels, json) when selected key labels -> send ~id:!last ~event ~time json
    | _ -> ()
  in
  Eio.Switch.run @@ fun sw ->
  (* Control's own changes, from now on. *)
  let ours = Eio.Stream.create 1024 in
  let watcher = !(ctx.next_watcher) in
  incr ctx.next_watcher;
  (* Never blocks a PUT: for a client too slow to take 1024 changes, the
     stream ends, and reconnecting gives it a snapshot. *)
  let overflowed = ref false in
  Hashtbl.replace ctx.watchers watcher (fun event name ->
      if Eio.Stream.length ours < 1024 then Eio.Stream.add ours (event, name) else overflowed := true);
  Eio.Switch.on_release sw (fun () -> Hashtbl.remove ctx.watchers watcher);
  let r, w = Eio.Process.pipe ~sw ctx.mgr in
  let _proc =
    Eio.Process.spawn ~sw ctx.mgr ~stdout:w
      [
        "podman"; "events"; "--format"; "json"; "--filter"; "type=container"; "--filter";
        "label=" ^ label; "--since=" ^ since_of_nanos resume;
      ]
  in
  Eio.Flow.close w;
  (* Podman is now recording from [resume]: list what exists, on resuming
     too, since an [update] is not replayed. The replay that follows
     brings deletions; its records are current, so it never undoes the
     snapshot. *)
  (match list_sandboxes ctx with
  | Ok l ->
      List.iter
        (fun s ->
          if selected s.key s.labels then
            send ~id:resume ~event:"snapshot" ~time:(now ()) (sandbox_json s))
        l
  | Error e -> Logs.warn (fun m -> m "events: %s" e));
  (* The snapshot is complete: a client may drop the sandboxes it knew of
     that were not in it. *)
  write_event
    (Printf.sprintf "id: %s\ndata: %s\n\n" resume
       (Yojson.Safe.to_string (`Assoc [ ("event", `String "synced"); ("time", `String (now ())) ])));
  let reader = Eio.Buf_read.of_flow ~max_size:(1024 * 1024) r in
  let rec podman_events () =
    let line = Eio.Buf_read.line reader in
    (match Yojson.Safe.from_string line with
    | exception Yojson.Json_error _ -> ()
    | ev -> (
        let nanos =
          match member "timeNano" ev with
          | Some (`Int n) -> Some (string_of_int n)
          | Some (`Intlit n) -> Some n
          | _ -> None
        in
        match (string_member "Name" ev, string_member "Status" ev, nanos) with
        | Some name, Some status, Some nanos
          when List.mem status state_events
               (* Podman's --since is the bound; this guards it. An event
                  that comes late, earlier than one already sent, is still
                  sent (records are current), under the latest id. *)
               && later nanos resume ->
            let labels =
              match member "Attributes" ev with
              | Some (`Assoc l) ->
                  List.filter_map (function k, `String v -> Some (k, v) | _ -> None) l
              | _ -> []
            in
            let gone () =
              let client = List.filter (fun (k, _) -> not (Spec.reserved_label k)) labels in
              Some (List.assoc_opt "abscind.key" labels, client, deleted_json ~name labels)
            in
            let time =
              match member "time" ev with
              | Some (`Int t) -> iso8601 (float_of_int t)
              | _ -> now ()
            in
            if later nanos !last then last := nanos;
            send_current ~event:status ~time ~gone name
        | _ -> ()));
    podman_events ()
  in
  (* They keep the id of the last Podman event; a client resuming from it
     gets their effect in the snapshot. A sandbox that is gone is left to
     Podman's remove event. *)
  let rec control_changes () =
    let event, name = Eio.Stream.take ours in
    if !overflowed then raise End_of_file;
    send_current ~event ~time:(now ()) ~gone:(fun () -> None) name;
    control_changes ()
  in
  (* A comment now and then, so that a client (or a proxy) whose peer went
     away finds out, and so that we do. *)
  let rec keepalive () =
    Eio.Time.sleep ctx.clock 15.0;
    write_event ": keepalive\n\n";
    keepalive ()
  in
  (* Podman's end, or an overflow (End_of_file), ends the stream with its
     last chunk; the client's going (Io) or stalling (Stalled) only stops
     it, and the caller drops the connection. *)
  match Eio.Fiber.any [ podman_events; control_changes; keepalive ] with
  | () -> ()
  | exception End_of_file ->
      Flush_deadline.string oc "0\r\n\r\n";
      Flush_deadline.flush ~clock:ctx.clock ~idle:30.0 oc

(* GET /v1/sandboxes/ID/logs: podman logs, stdout and stderr together. *)
let valid_since s =
  s <> "" && String.length s <= 64 && s.[0] <> '-'
  && String.for_all (fun c -> Spec.is_alnum c || String.contains ":.+-" c) s

let logs_stream (ctx : _ ctx) ~name ~follow ~since ~tail oc =
  Eio.Switch.run @@ fun sw ->
  let r, w = Eio.Process.pipe ~sw ctx.mgr in
  let args =
    [ "podman"; "logs" ]
    @ (if follow then [ "--follow" ] else [])
    (* One argument each, so that a value can never be read as an option. *)
    @ (match since with Some s -> [ "--since=" ^ s ] | None -> [])
    @ (match tail with Some n -> [ "--tail=" ^ string_of_int n ] | None -> [])
    @ [ "--"; name ]
  in
  let _proc = Eio.Process.spawn ~sw ctx.mgr ~stdout:w ~stderr:w args in
  Eio.Flow.close w;
  let buf = Cstruct.create 4096 in
  let rec copy () =
    let n = Eio.Flow.single_read r buf in
    write_chunk oc (Cstruct.to_string (Cstruct.sub buf 0 n));
    copy ()
  in
  (* The switch's end kills podman logs, if the client left first. *)
  match copy () with
  | () -> ()
  | exception End_of_file -> (try end_chunks oc with Eio.Io _ -> ())
  | exception Eio.Io _ -> ()
