(* See relay.mli. Everything here runs in one domain: state changes happen
   between effects, so no lock is needed around them. Only writes to the
   agent, which may block, are serialised. *)

type conn = {
  queue : string Queue.t;
  wake : Eio.Condition.t;
  mutable closed : bool;
  mutable ends_channel : bool;  (** Its queue holds the exit frame last. *)
  on_end : unit -> unit;  (** Called when it hands over the exit frame. *)
}

type t = {
  sw : Eio.Switch.t;
  channel : string;
  to_agent : string -> unit;
  write_lock : Eio.Mutex.t;
  serve : string -> Yojson.Safe.t -> (Yojson.Safe.t, Jsonrpc.Error.t) result;
  log : (int * string) Queue.t;  (** Frames to the host, oldest first. *)
  mutable next_seq : int;
  for_host : (string, int * string) Hashtbl.t;
      (** The agent's requests the host has not answered, by id: their
          seq and frame. *)
  for_agent : (string, Yojson.Safe.t) Hashtbl.t;
      (** The host's requests the agent has not answered: their ids. *)
  mutable epoch : int option;  (** The highest seen. *)
  mutable last_host_seq : int;  (** Within [epoch]. *)
  mutable attached : conn option;
  mutable exit_frame : string option;
  exit_delivered : unit Eio.Promise.t * unit Eio.Promise.u;
}

let src = Logs.Src.create "relay"

module Log = (val Logs.src_log src : Logs.LOG)

let create ~sw ~channel ~to_agent ~serve =
  {
    sw;
    channel;
    to_agent;
    write_lock = Eio.Mutex.create ();
    serve;
    log = Queue.create ();
    next_seq = 1;
    for_host = Hashtbl.create 8;
    for_agent = Hashtbl.create 8;
    epoch = None;
    last_host_seq = 0;
    attached = None;
    exit_frame = None;
    exit_delivered = Eio.Promise.create ();
  }

let channel t = t.channel
let last_seq t = t.next_seq - 1
let pending_for_host t = Hashtbl.length t.for_host
let exit_delivered t = fst t.exit_delivered

(* --- Messages ----------------------------------------------------------- *)

let member k = function `Assoc l -> List.assoc_opt k l | _ -> None

type kind = Request of string * Yojson.Safe.t | Notification | Response of Yojson.Safe.t | Other

let classify msg =
  match (member "method" msg, member "id" msg) with
  | Some (`String m), Some id -> Request (m, id)
  | Some (`String _), None -> Notification
  | None, Some id when member "result" msg <> None || member "error" msg <> None -> Response id
  | _ -> Other

let id_key id = Yojson.Safe.to_string id

let line json = Yojson.Safe.to_string json ^ "\n"

let error_response id code message =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", id);
      ("error", `Assoc [ ("code", `Int code); ("message", `String message) ]);
    ]

let write_agent t json =
  Eio.Mutex.use_rw ~protect:true t.write_lock (fun () -> t.to_agent (line json))

(* A1: the agent is told files and terminals are available; the relay
   serves them, whatever the host declared. *)
let served_locally m = String.starts_with ~prefix:"fs/" m || String.starts_with ~prefix:"terminal/" m

let rewrite_initialize msg =
  let set k v l = (k, v) :: List.remove_assoc k l in
  match msg with
  | `Assoc fields ->
      let params = match List.assoc_opt "params" fields with Some (`Assoc p) -> p | _ -> [] in
      let caps =
        match List.assoc_opt "clientCapabilities" params with Some (`Assoc c) -> c | _ -> []
      in
      let caps =
        caps
        |> set "fs" (`Assoc [ ("readTextFile", `Bool true); ("writeTextFile", `Bool true) ])
        |> set "terminal" (`Bool true)
      in
      `Assoc (set "params" (`Assoc (set "clientCapabilities" (`Assoc caps) params)) fields)
  | other -> other

(* --- To the host ------------------------------------------------------- *)

let push conn frame =
  if not conn.closed then (
    Queue.push frame conn.queue;
    Eio.Condition.broadcast conn.wake)

(* What a closed connection had not yet sent is dropped: the host gets it
   on attaching again. *)
let close_conn conn =
  conn.closed <- true;
  Queue.clear conn.queue;
  Eio.Condition.broadcast conn.wake

(* Number, log and send one message to the host. *)
let to_host t msg =
  let seq = t.next_seq in
  t.next_seq <- seq + 1;
  let frame = Yojson.Safe.to_string (`Assoc [ ("seq", `Int seq); ("msg", msg) ]) in
  Queue.push (seq, frame) t.log;
  (match classify msg with
  | Request (_, id) -> Hashtbl.replace t.for_host (id_key id) (seq, frame)
  | _ -> ());
  Option.iter (fun c -> push c frame) t.attached

(* --- From the agent ---------------------------------------------------- *)

let from_agent t text =
  match Yojson.Safe.from_string text with
  | exception Yojson.Json_error e -> Log.warn (fun m -> m "agent sent invalid JSON: %s" e)
  | (`Assoc _ as msg) -> (
      match classify msg with
      | Request (m, id) when served_locally m ->
          let params = Option.value (member "params" msg) ~default:`Null in
          Eio.Fiber.fork ~sw:t.sw (fun () ->
              let reply =
                match t.serve m params with
                | Ok result -> `Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ]
                | Error e -> (
                    match Jsonrpc.Error.to_json e with
                    | err -> `Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("error", err) ])
                | exception exn ->
                    error_response id (-32603) ("internal error: " ^ Printexc.to_string exn)
              in
              try write_agent t reply
              with exn -> Log.warn (fun f -> f "answering %s: %s" m (Printexc.to_string exn)))
      | Response id ->
          Hashtbl.remove t.for_agent (id_key id);
          to_host t msg
      | Request _ | Notification | Other -> to_host t msg)
  | _ -> Log.warn (fun m -> m "agent sent a non-object")

let agent_exited t status =
  if t.exit_frame = None then (
    (* Fail what the host still waits for, in the channel, so that a host
       attaching later learns it too. *)
    let waiting = Hashtbl.fold (fun _ id acc -> id :: acc) t.for_agent [] in
    Hashtbl.reset t.for_agent;
    List.iter (fun id -> to_host t (error_response id (-32603) "the agent exited")) waiting;
    let frame = Yojson.Safe.to_string (`Assoc [ ("exit", `Assoc [ ("status", status) ]) ]) in
    t.exit_frame <- Some frame;
    match t.attached with
    | Some c ->
        push c frame;
        c.ends_channel <- true
    | None -> ())

(* --- From the host ----------------------------------------------------- *)

let is_attached t conn = match t.attached with Some c -> c == conn | None -> false

let from_host t conn text =
  if not (is_attached t conn) then ()
  else
    match Yojson.Safe.from_string text with
    | exception Yojson.Json_error e -> Log.warn (fun m -> m "host sent invalid JSON: %s" e)
    | frame -> (
        match (member "seq" frame, member "msg" frame, member "ack" frame) with
        | Some (`Int seq), Some (`Assoc _ as msg), None ->
            if seq <= t.last_host_seq then
              Log.debug (fun m -> m "dropping host seq %d (have %d)" seq t.last_host_seq)
            else (
              if seq > t.last_host_seq + 1 then
                Log.warn (fun m -> m "host seq jumps from %d to %d" t.last_host_seq seq);
              t.last_host_seq <- seq;
              match classify msg with
              | Request (m, id) ->
                  (* After the exit, the exit frame is the answer: nothing
                     more is logged, so that a replay and a live host see
                     the same channel, ending with it. *)
                  if t.exit_frame <> None then
                    Log.info (fun m -> m "dropping a request after the agent's exit")
                  else (
                    Hashtbl.replace t.for_agent (id_key id) id;
                    let msg = if m = "initialize" then rewrite_initialize msg else msg in
                    write_agent t msg)
              | Response id ->
                  Hashtbl.remove t.for_host (id_key id);
                  if t.exit_frame = None then write_agent t msg
              | Notification -> if t.exit_frame = None then write_agent t msg
              | Other -> Log.warn (fun m -> m "host sent an invalid message"))
        | None, None, Some (`Int n) ->
            (* Forget what the host has, except requests it must still
               answer: those are sent again on the next attach. *)
            let rec trim () =
              match Queue.peek_opt t.log with
              | Some (seq, _) when seq <= n ->
                  ignore (Queue.pop t.log);
                  trim ()
              | _ -> ()
            in
            trim ()
        | _ -> Log.warn (fun m -> m "host sent an invalid frame"))

let from_host t conn text =
  try from_host t conn text
  with exn -> Log.warn (fun m -> m "relaying to the agent: %s" (Printexc.to_string exn))

(* --- Attaching --------------------------------------------------------- *)

type attach_error = Stale_epoch of int

let attach t ~epoch ~after ~channel =
  match t.epoch with
  | Some highest when epoch < highest -> Error (Stale_epoch highest)
  | _ ->
      if t.epoch <> Some epoch then (
        (* A new host: its numbering starts again. *)
        t.epoch <- Some epoch;
        t.last_host_seq <- 0);
      Option.iter close_conn t.attached;
      let conn =
        {
          queue = Queue.create ();
          wake = Eio.Condition.create ();
          closed = false;
          ends_channel = false;
          on_end =
            (fun () -> try Eio.Promise.resolve (snd t.exit_delivered) () with Invalid_argument _ -> ());
        }
      in
      t.attached <- Some conn;
      let hello =
        `Assoc
          [
            ( "hello",
              `Assoc [ ("channel", `String t.channel); ("lastHostSeq", `Int t.last_host_seq) ] );
          ]
      in
      Queue.push (Yojson.Safe.to_string hello) conn.queue;
      (* [after] counts only with this channel's id, and within its end. *)
      let after =
        match (after, channel) with
        | Some a, Some c when c = t.channel && a <= last_seq t -> max a 0
        | _ -> 0
      in
      (* Everything after [after], and the agent's requests the host has
         not answered, even those [after] covers: it may have lost them (a
         new epoch). In seq order, each once. *)
      let replay = Queue.fold (fun acc (seq, f) -> if seq > after then (seq, f) :: acc else acc) [] t.log in
      Hashtbl.fold (fun _ entry acc -> entry :: acc) t.for_host replay
      |> List.sort_uniq (fun (a, _) (b, _) -> compare a b)
      |> List.iter (fun (_, frame) -> Queue.push frame conn.queue);
      (match t.exit_frame with
      | Some frame ->
          Queue.push frame conn.queue;
          conn.ends_channel <- true
      | None -> ());
      Ok conn

let detach t conn =
  close_conn conn;
  if is_attached t conn then t.attached <- None

let next_frame conn =
  let rec loop () =
    match Queue.take_opt conn.queue with
    | Some frame ->
        if conn.ends_channel && Queue.is_empty conn.queue then (
          conn.on_end ();
          close_conn conn);
        Some frame
    | None when conn.closed -> None
    | None ->
        Eio.Condition.await_no_mutex conn.wake;
        loop ()
  in
  loop ()
