(** Append-only, per-session event logs with sequence numbers and replay.

    Events are appended before they are fanned out. Subscribers receive a
    replay snapshot and a live stream; [subscribe] takes both without yielding,
    so no event can fall between them. *)

type event = {
  seq : int;
  ts : int;
  session_id : string;
  kind : string;
  fields : (string * Yojson.Safe.t) list;
}

let to_json event =
  `Assoc
    ([
       ("seq", `Int event.seq);
       ("ts", `Int event.ts);
       ("sessionId", `String event.session_id);
       ("type", `String event.kind);
     ]
    @ event.fields)

type session_log = {
  mutable next_seq : int;
  mutable events : event list; (* newest first *)
  mutable subscribers : event Eio.Stream.t list;
}

type t = { sessions : (string, session_log) Hashtbl.t }

let create () = { sessions = Hashtbl.create 8 }

let get_log t session_id =
  match Hashtbl.find_opt t.sessions session_id with
  | Some log -> log
  | None ->
      let log = { next_seq = 1; events = []; subscribers = [] } in
      Hashtbl.add t.sessions session_id log;
      log

let now_ms () = int_of_float (Unix.gettimeofday () *. 1000.)

let append t ~session_id ~kind ~fields =
  let log = get_log t session_id in
  let seq = log.next_seq in
  log.next_seq <- seq + 1;
  let event = { seq; ts = now_ms (); session_id; kind; fields } in
  log.events <- event :: log.events;
  List.iter (fun stream -> Eio.Stream.add stream event) log.subscribers;
  event

let since t ~session_id ~after =
  let log = get_log t session_id in
  List.rev log.events |> List.filter (fun event -> event.seq > after)

let subscribe t ~session_id ~after =
  let log = get_log t session_id in
  let stream = Eio.Stream.create max_int in
  let replay = since t ~session_id ~after in
  log.subscribers <- stream :: log.subscribers;
  (replay, stream)

let unsubscribe t ~session_id stream =
  let log = get_log t session_id in
  log.subscribers <- List.filter (fun s -> not (s == stream)) log.subscribers

let event_count t ~session_id =
  let log = get_log t session_id in
  log.next_seq - 1
