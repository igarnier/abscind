(* See relay.mli. Everything here runs in one domain: state changes happen
   between effects, so no lock is needed around them. Writes to the agent,
   which may block, go through one writer fiber (C9). *)

type conn = {
  queue : string Queue.t;
  wake : Eio.Condition.t;
  mutable closed : bool;
  mutable ends_channel : bool;  (** Its queue holds the exit frame last. *)
  on_end : unit -> unit;  (** Called when it hands over the exit frame. *)
  mutable unacked_frames : int;  (** The host's frames taken since the last ack (or the hello). *)
  mutable unacked_bytes : int;
  mutable last_unacked : float;  (** When the last of them came. *)
  mutable ack_timer : bool;  (** A fiber will send the ack once they stop coming. *)
}

type snapshot = { channel : string; prompts : Yojson.Safe.t list; last_seq : int }

type t = {
  sw : Eio.Switch.t;
  channel : string;
  to_agent : string -> unit;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  write_timeout : float;
  agent_queue : string Queue.t;
      (** Lines for the agent, [max_queued] at most. One fiber writes them:
          a sender that is cancelled never leaves half a line on the
          agent's input. *)
  queue_changed : Eio.Condition.t;  (** A line queued or taken. *)
  mutable broken : bool;  (** A write to the agent failed or stalled: nothing more is written. *)
  on_write_failed : string -> unit;
  serve : string -> Yojson.Safe.t -> (Yojson.Safe.t, Jsonrpc.Error.t) result;
  log : (int * string) Queue.t;  (** Frames to the host, oldest first. *)
  mutable next_seq : int;
  for_host : (string, int * string) Hashtbl.t;
      (** The agent's requests the host has not answered, by id: their
          seq and frame. *)
  for_agent : (string, Yojson.Safe.t) Hashtbl.t;
      (** The host's requests the agent has not answered: their ids. *)
  prompts : (string, Yojson.Safe.t) Hashtbl.t;
      (** Those that are session/prompt: turns in progress. *)
  mutable epoch : int option;  (** The highest seen. *)
  mutable last_host_seq : int;  (** Within [epoch]. *)
  mutable attached : conn option;
  mutable exit_frame : string option;
  exit_delivered : unit Eio.Promise.t * unit Eio.Promise.u;
  bridge : (name:string -> server_id:string -> Yojson.Safe.t) option;
      (** How an [acp] MCP server becomes a server the agent can run. *)
  mutable agent_acp : bool;  (** The agent takes [acp] MCP servers itself. *)
  mutable initialize_id : string option;  (** The host's initialize. *)
  mcp_servers : (string, unit) Hashtbl.t;  (** Declared [acp] serverIds. *)
  mutable next_own : int;
  own : (string, (Yojson.Safe.t, Yojson.Safe.t) result Eio.Promise.u) Hashtbl.t;
      (** agentd's own requests to the host (MCP over ACP for a bridge),
          by id: ["agentd/N"], apart from the agent's ids. *)
}

let src = Logs.Src.create "relay"

module Log = (val Logs.src_log src : Logs.LOG)

let create ?(write_timeout = 30.0) ~sw ~clock ~channel ~to_agent ~on_write_failed ~serve ~bridge () =
  let t =
  {
    sw;
    channel;
    to_agent;
    clock;
    write_timeout;
    agent_queue = Queue.create ();
    queue_changed = Eio.Condition.create ();
    broken = false;
    on_write_failed;
    serve;
    log = Queue.create ();
    next_seq = 1;
    for_host = Hashtbl.create 8;
    for_agent = Hashtbl.create 8;
    prompts = Hashtbl.create 2;
    epoch = None;
    last_host_seq = 0;
    attached = None;
    exit_frame = None;
    exit_delivered = Eio.Promise.create ();
    bridge;
    agent_acp = false;
    initialize_id = None;
    mcp_servers = Hashtbl.create 4;
    next_own = 1;
    own = Hashtbl.create 8;
  }
  in
  (* After a failure it keeps taking lines, and drops them, so that a
     sender waiting for room returns. A daemon: lines still queued when
     [sw] ends are lost, and the agent goes with it anyway. *)
  let rec next_line () =
    match Queue.take_opt t.agent_queue with
    | Some text ->
        Eio.Condition.broadcast t.queue_changed;
        text
    | None ->
        Eio.Condition.await_no_mutex t.queue_changed;
        next_line ()
  in
  let rec writer () =
    let text = next_line () in
    (if not t.broken then
       let fail reason =
         t.broken <- true;
         Log.err (fun m -> m "writing to the agent: %s" reason);
         t.on_write_failed reason
       in
       match Jsonrpc.write_in_pieces ~clock ~timeout:write_timeout to_agent text with
       | () -> ()
       | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
       | exception Jsonrpc.Stalled ->
           fail (Printf.sprintf "the agent took nothing for %gs" write_timeout)
       | exception exn -> fail (Printexc.to_string exn));
    writer ()
  in
  Eio.Fiber.fork_daemon ~sw writer;
  t

let channel t = t.channel
let last_seq t = t.next_seq - 1
let pending_for_host t = Hashtbl.length t.for_host
let exit_delivered t = fst t.exit_delivered

(* --- Messages ----------------------------------------------------------- *)

let member = Json_member.member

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

let max_queued = 16

(* The acks to the host: one once [ack_frames] frames or [ack_bytes] bytes
   are unacknowledged, or [ack_delay] seconds after the last one came. *)
let ack_frames = 64
let ack_bytes = 256 * 1024
let ack_delay = 1.0

(* Waits while the queue for the agent is full. The room is there until the
   caller yields. *)
let rec await_room t =
  if Queue.length t.agent_queue >= max_queued then (
    Eio.Condition.await_no_mutex t.queue_changed;
    await_room t)

(* Queues a line for the agent, after [await_room]. Never yields: see
   [from_host]. *)
let queue_for_agent t json =
  if t.broken then Log.debug (fun m -> m "dropping a line for the agent: writing to it failed")
  else (
    Queue.push (line json) t.agent_queue;
    Eio.Condition.broadcast t.queue_changed)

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

(* MCP over ACP (the RFD "MCP over ACP"). The host learns that it may
   declare [acp] servers; for an agent that cannot take them, each becomes
   a bridge the agent runs (agentd mcp-relay), which reaches the host
   through agentd with [mcp/message] requests of agentd's own. An agent
   that takes them gets them as they are. *)
let set_field k v = function `Assoc l -> `Assoc ((k, v) :: List.remove_assoc k l) | other -> other

(* Only a result that is an object is rewritten: an error answer (or an
   odd result) goes to the host as it is (C1). *)
let rewrite_initialize_result t msg =
  match member "result" msg with
  | Some (`Assoc _ as result) ->
      let caps = Option.value (member "agentCapabilities" result) ~default:(`Assoc []) in
      let mcp = Option.value (member "mcpCapabilities" caps) ~default:(`Assoc []) in
      t.agent_acp <- member "acp" mcp = Some (`Bool true);
      if t.agent_acp || t.bridge = None then msg
      else
        let mcp = set_field "acp" (`Bool true) mcp in
        let caps = set_field "mcpCapabilities" mcp caps in
        set_field "result" (set_field "agentCapabilities" caps result) msg
  | _ -> msg

let rewrite_mcp_servers t msg =
  match (t.bridge, member "params" msg) with
  | Some bridge, Some params when not t.agent_acp -> (
      match member "mcpServers" params with
      | Some (`List servers) ->
          let servers =
            List.map
              (fun s ->
                match (member "type" s, member "name" s, member "serverId" s) with
                | Some (`String "acp"), Some (`String name), Some (`String server_id) ->
                    Hashtbl.replace t.mcp_servers server_id ();
                    bridge ~name ~server_id
                | _ -> s)
              servers
          in
          set_field "params" (set_field "mcpServers" (`List servers) params) msg
      | _ -> msg)
  | _ -> msg

let mcp_server_declared t server_id = Hashtbl.mem t.mcp_servers server_id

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

(* Not after the exit frame, which is the channel's last. *)
let send_ack t conn =
  conn.unacked_frames <- 0;
  conn.unacked_bytes <- 0;
  if not conn.ends_channel then push conn (Yojson.Safe.to_string (`Assoc [ ("ack", `Int t.last_host_seq) ]))

(* A host's frame was taken (counted in [last_host_seq]). Yields only at
   the end, in [Fiber.fork_daemon]: see [from_host]. *)
let taken t conn bytes =
  conn.unacked_frames <- conn.unacked_frames + 1;
  conn.unacked_bytes <- conn.unacked_bytes + bytes;
  conn.last_unacked <- Eio.Time.now t.clock;
  if conn.unacked_frames >= ack_frames || conn.unacked_bytes >= ack_bytes then send_ack t conn
  else if not conn.ack_timer then (
    conn.ack_timer <- true;
    (* A daemon: it does not hold [sw] open. *)
    Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
        let rec wait () =
          let left = conn.last_unacked +. ack_delay -. Eio.Time.now t.clock in
          if conn.closed || conn.unacked_frames = 0 then conn.ack_timer <- false
          else if left > 0.0 then (
            Eio.Time.sleep t.clock left;
            wait ())
          else (
            conn.ack_timer <- false;
            send_ack t conn)
        in
        wait ();
        `Stop_daemon))

(* --- From the agent ---------------------------------------------------- *)

(* The ids of agentd's own requests to the host ([request_host]). *)
let own_prefix = "agentd/"
let own_id = function `String s -> String.starts_with ~prefix:own_prefix s | _ -> false

let from_agent t text =
  match Yojson.Safe.from_string text with
  | exception Yojson.Json_error e -> Log.warn (fun m -> m "agent sent invalid JSON: %s" (Log_text.shown e))
  | (`Assoc _ as msg) -> (
      match classify msg with
      | Request (m, id) when own_id id ->
          (* The host could not tell it from agentd's own request of that id,
             whose answer it would take (C4). *)
          Log.warn (fun f -> f "refusing the agent's %s: its id is one of agentd's" (Log_text.shown m));
          Eio.Fiber.fork ~sw:t.sw (fun () ->
              await_room t;
              queue_for_agent t (error_response id (-32600) ("ids starting with " ^ own_prefix ^ " are agentd's")))
      | Request (m, id) when served_locally m ->
          let params = Option.value (member "params" msg) ~default:`Null in
          Eio.Fiber.fork ~sw:t.sw (fun () ->
              let reply =
                match t.serve m params with
                | Ok result -> `Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ]
                | Error e -> (
                    match Jsonrpc.Error.to_json e with
                    | err -> `Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("error", err) ])
                | exception (Eio.Cancel.Cancelled _ as e) -> raise e
                | exception exn ->
                    error_response id (-32603) ("internal error: " ^ Log_text.shown ~max:500 (Printexc.to_string exn))
              in
              try
                await_room t;
                queue_for_agent t reply
              with
              | Eio.Cancel.Cancelled _ as e -> raise e
              | exn ->
                Log.warn (fun f -> f "answering %s: %s" (Log_text.shown m) (Log_text.shown ~max:500 (Printexc.to_string exn))))
      | Response id ->
          (* No yield from here to the answer's number ([to_host]): a
             [snapshot] without the prompt has its answer's seq within
             [last_seq]. The same in [agent_exited]. *)
          Hashtbl.remove t.for_agent (id_key id);
          Hashtbl.remove t.prompts (id_key id);
          let msg =
            if Some (id_key id) = t.initialize_id then rewrite_initialize_result t msg else msg
          in
          to_host t msg
      | Request _ | Notification | Other -> to_host t msg)
  | _ -> Log.warn (fun m -> m "agent sent a non-object")

let agent_exited t status =
  if t.exit_frame = None then (
    (* Fail what the host still waits for, in the channel, so that a host
       attaching later learns it too. *)
    let waiting = Hashtbl.fold (fun _ id acc -> id :: acc) t.for_agent [] in
    Hashtbl.reset t.for_agent;
    Hashtbl.reset t.prompts;
    List.iter (fun id -> to_host t (error_response id (-32603) "the agent exited")) waiting;
    Hashtbl.iter
      (fun _ u -> try Eio.Promise.resolve u (Error (`String "the agent exited")) with Invalid_argument _ -> ())
      t.own;
    Hashtbl.reset t.own;
    let frame = Yojson.Safe.to_string (`Assoc [ ("exit", `Assoc [ ("status", status) ]) ]) in
    t.exit_frame <- Some frame;
    match t.attached with
    | Some c ->
        push c frame;
        c.ends_channel <- true
    | None -> ())

(* --- From the host ----------------------------------------------------- *)

let is_attached t conn = match t.attached with Some c -> c == conn | None -> false

(* Whether a host's message goes to the agent's queue: none does after the
   agent's exit. *)
let goes_to_agent t msg =
  t.exit_frame = None
  &&
  match classify msg with
  | Request _ | Notification -> true
  | Response id -> not (Hashtbl.mem t.own (id_key id))
  | Other -> false

(* The wait for room comes first, then, without a yield, the frame is
   counted ([last_host_seq]), recorded ([for_agent], [prompts]) and queued.
   So a frame counted or recorded is always queued, whatever happens to its
   connection: this fiber is cancelled with it (another attaches), and can
   only be so while it waits, when the frame does not count yet and the host
   sends it again. *)
let from_host t conn text =
  if not (is_attached t conn) then ()
  else
    match Yojson.Safe.from_string text with
    | exception Yojson.Json_error e -> Log.warn (fun m -> m "host sent invalid JSON: %s" (Log_text.shown e))
    | frame -> (
        (match member "msg" frame with Some msg when goes_to_agent t msg -> await_room t | _ -> ());
        match (member "seq" frame, member "msg" frame, member "ack" frame) with
        | _ when not (is_attached t conn) -> ()  (* Replaced while it waited. *)
        | Some (`Int seq), Some (`Assoc _ as msg), None ->
            if seq <= t.last_host_seq then
              Log.debug (fun m -> m "dropping host seq %d (have %d)" seq t.last_host_seq)
            else (
              if seq > t.last_host_seq + 1 then
                Log.warn (fun m -> m "host seq jumps from %d to %d" t.last_host_seq seq);
              t.last_host_seq <- seq;
              (match classify msg with
              | Request (m, id) ->
                  (* After the exit, the exit frame is the answer: nothing
                     more is logged, so that a replay and a live host see
                     the same channel, ending with it. *)
                  if t.exit_frame <> None then
                    Log.info (fun m -> m "dropping a request after the agent's exit")
                  else (
                    Hashtbl.replace t.for_agent (id_key id) id;
                    if m = "session/prompt" then Hashtbl.replace t.prompts (id_key id) id;
                    let msg =
                      match m with
                      | "initialize" ->
                          t.initialize_id <- Some (id_key id);
                          rewrite_initialize msg
                      | "session/new" | "session/load" | "session/resume" -> rewrite_mcp_servers t msg
                      | _ -> msg
                    in
                    queue_for_agent t msg)
              | Response id -> (
                  Hashtbl.remove t.for_host (id_key id);
                  match Hashtbl.find_opt t.own (id_key id) with
                  | Some u ->
                      (* An answer to agentd's own request. *)
                      Hashtbl.remove t.own (id_key id);
                      let outcome =
                        match (member "result" msg, member "error" msg) with
                        | Some r, _ -> Ok r
                        | None, Some e -> Error e
                        | None, None -> Error (`String "an empty answer")
                      in
                      (try Eio.Promise.resolve u outcome with Invalid_argument _ -> ())
                  | None -> if t.exit_frame = None then queue_for_agent t msg)
              | Notification -> if t.exit_frame = None then queue_for_agent t msg
              | Other -> Log.warn (fun m -> m "host sent an invalid message"));
              taken t conn (String.length text))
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
  with Eio.Cancel.Cancelled _ as e -> raise e | exn -> Log.warn (fun m -> m "relaying to the agent: %s" (Log_text.shown ~max:500 (Printexc.to_string exn)))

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
          unacked_frames = 0;
          unacked_bytes = 0;
          last_unacked = 0.0;
          ack_timer = false;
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

(* --- agentd's own requests ---------------------------------------------- *)

let request_host t ?(on_id = ignore) ~method_ params =
  if t.exit_frame <> None then Error (`String "the agent exited")
  else (
    let id = `String (own_prefix ^ string_of_int t.next_own) in
    t.next_own <- t.next_own + 1;
    let promise, u = Eio.Promise.create () in
    Hashtbl.replace t.own (id_key id) u;
    on_id id;
    to_host t
      (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("method", `String method_); ("params", params) ]);
    Eio.Promise.await promise)

let notify_host t ~method_ params =
  if t.exit_frame = None then
    to_host t (`Assoc [ ("jsonrpc", `String "2.0"); ("method", `String method_); ("params", params) ])

let turn_in_progress t = Hashtbl.length t.prompts > 0

let snapshot t : snapshot =
  { channel = t.channel; prompts = Hashtbl.fold (fun _ id acc -> id :: acc) t.prompts []; last_seq = last_seq t }
