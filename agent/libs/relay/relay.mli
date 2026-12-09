(** The relay between a host outside the sandbox (the ACP client) and the
    agent inside it: agentd's relay mode, amendments A1 and A2.

    Messages are JSON-RPC, passed through unchanged except:

    - [initialize]'s client capabilities, rewritten to declare files and
      terminals, which the relay serves itself (A1): the agent's [fs/*] and
      [terminal/*] requests never reach the host;
    - the envelope: each message to the host is a frame
      [{"seq": n, "msg": m}], numbered from 1 within the channel, and each
      from the host is [{"seq": n, "msg": m}], numbered from 1 within the
      host's epoch (A2).

    Every frame sent to the host is logged, and replayed to a host that
    attaches again ({!attach}). Requests outlive detachment: a request the
    agent made of the host is sent again on every attach until the host
    answers it, and a request the host made of the agent fails only when the
    agent exits.

    The relay acknowledges the host's frames with [{"ack": n}] once it has
    taken those up to [n] (they count in the next hello's [lastHostSeq]):
    when 64 frames or 256 KiB are unacknowledged, or 1 s after the last of
    them came. So a host may forget them as they are acknowledged, rather
    than only at a hello.

    There is one channel per agent process, and at most one host attached
    at a time. This module does no I/O of its own: frames come and go as
    strings, through {!from_agent}, {!from_host} and {!next_frame}. *)

type t

val create :
  ?write_timeout:float ->
  sw:Eio.Switch.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  channel:string ->
  to_agent:(string -> unit) ->
  on_write_failed:(string -> unit) ->
  serve:(string -> Yojson.Safe.t -> (Yojson.Safe.t, Jsonrpc.Error.t) result) ->
  bridge:(name:string -> server_id:string -> Yojson.Safe.t) option ->
  unit ->
  t
(** [create ~sw ~clock ~channel ~to_agent ~on_write_failed ~serve ()]
    relays for one agent process. [channel] identifies it to hosts (see
    {!attach}); [serve method_ params] answers the agent's [fs/*] and
    [terminal/*] requests, in a fiber of [sw] each.

    Lines for the agent (each a message, newline included) are queued, at
    most 16, and written by one daemon fiber of [sw] with [to_agent], in
    pieces of at most 4096 bytes (see {!Jsonrpc.write_in_pieces}). If
    [to_agent] raises, or a piece is not written within [write_timeout]
    seconds (default 30: the agent took nothing for that long), the relay
    writes nothing more to the agent and calls [on_write_failed reason]
    once; the caller is expected to stop the agent, whose exit then ends
    the channel ({!agent_exited}).

    [bridge] enables MCP over ACP (the RFD "MCP over ACP") for an agent
    that does not support it: the host is told the agent takes [acp] MCP
    servers ([mcpCapabilities.acp] in the answer to its [initialize]), and
    each one it declares in [session/new], [session/load] or
    [session/resume] is replaced by [bridge ~name ~server_id], an MCP
    server entry the agent can run (a stdio bridge), which reaches the host
    through {!request_host}. An agent that advertises [acp] itself gets the
    servers unchanged. *)

val channel : t -> string

val from_agent : t -> string -> unit
(** One line from the agent's stdout. Lines that are not JSON objects are
    logged and dropped. *)

val agent_exited : t -> Yojson.Safe.t -> unit
(** The agent is gone, with this exit status (sent as is): the host's
    requests still waiting fail (errors in the channel), and the channel
    ends with the frame [{"exit": {"status": status}}], which answers
    everything else: requests the host sends after it are dropped. *)

(** {1 Hosts}

    Host request ids must be unique across epochs (coalesce prefixes them
    with the epoch, ["7:42"]): the agent's answer to an earlier epoch's
    request is forwarded as is, since the host may want it (a
    [session/prompt] answer ends that turn), and a replay holds earlier
    epochs' answers too. *)

type conn
(** An attached host. *)

type attach_error =
  | Stale_epoch of int  (** A higher epoch, given here, has attached. *)

val attach :
  t -> epoch:int -> after:int option -> channel:string option -> (conn, attach_error) result
(** A host attaches. Epochs only increase: a lower one than the highest
    seen is refused; a higher one starts the host's numbering again; the
    same one is a reconnection. Either way the connection attached so far,
    if any, is closed.

    The new connection's first frame is
    [{"hello": {"channel": c, "lastHostSeq": n}}], [n] being the last host
    seq received in this epoch: the host resends what follows. Then come
    the agent's requests the host has not answered that [after] covers,
    then every frame after [after], then live frames. [after] counts only
    with [channel] equal to this channel's id and within its end; otherwise
    the host gets everything. After the agent's exit, the replay ends with
    the exit frame and the connection closes.

    Order, promised: after the hello, a connection's frames come in
    strictly ascending seq, each once. The replay (the unanswered requests,
    which may be at or below [after], merged with every frame after it)
    comes first, then live frames, each above all of the replay. Acks, which
    have no seq, come among them, each with a higher [n] than the hello's
    and the connection's earlier acks; none after the exit frame, which has
    no seq either and is last. So a host may drop, as seen, any frame at or
    below the highest seq it has taken on that connection. *)

val next_frame : conn -> string option
(** The next frame for the host, waiting for one if needed; [None] once
    the connection is closed (replaced, detached, or the channel ended and
    its last frame was taken). *)

val from_host : t -> conn -> string -> unit
(** One frame from the host: [{"seq": n, "msg": m}], or [{"ack": n}],
    which lets the relay forget the frames up to [n] (except requests still
    waiting for the host). Frames on a connection that is no longer the
    attached one, duplicates and invalid frames are dropped.

    Waits while the agent's queue is full. Cancelled then, the frame was not
    received: it is not in the next hello's [lastHostSeq], nor in an ack. A
    frame that is received goes to the agent even if its connection ends at
    once. *)

val detach : t -> conn -> unit
(** The host went away; its connection is closed. Requests stay open. *)

val exit_delivered : t -> unit Eio.Promise.t
(** Resolved once a host connection has taken the channel's last frame
    from {!next_frame}: handed to the transport, not necessarily received.
    A host that misses it learns the status from the sandbox's record. *)

(** {1 agentd's own requests}

    For MCP over ACP on behalf of a bridge. They travel in the channel like
    the agent's requests (numbered, logged, sent again on every attach
    until answered), with ids of the form ["agentd/N"]. A request of the
    agent's whose id starts with ["agentd/"] is refused with an error, and
    does not reach the host. *)

val request_host :
  t -> ?on_id:(Yojson.Safe.t -> unit) -> method_:string -> Yojson.Safe.t ->
  (Yojson.Safe.t, Yojson.Safe.t) result
(** [request_host t ~method_ params] sends a request to the host and waits
    for its answer: [Ok result] or [Error error] (the JSON-RPC error
    object). [on_id] learns the request's id first (for a cancellation).
    Fails at once, or when it happens, if the agent has exited. *)

val notify_host : t -> method_:string -> Yojson.Safe.t -> unit

val turn_in_progress : t -> bool
(** Whether a [session/prompt] from the host is unanswered: a turn is in
    progress (blocked on a permission request included). *)

type snapshot = {
  channel : string;
  prompts : Yojson.Safe.t list;
      (** The ids, as sent, of the host's [session/prompt] requests that are
          not answered, in no particular order. *)
  last_seq : int;  (** The last seq given to a frame for the host; 0 for none. *)
}

val snapshot : t -> snapshot
(** All of one moment: a prompt received on this channel and not in
    [prompts] has its answer (the agent's, or the error its exit gave) at or
    below [last_seq]. Only {!attach} makes sure that no prompt of an earlier
    connection is received later. *)

val mcp_server_declared : t -> string -> bool
(** Whether the host has declared this [acp] serverId (and it was
    bridged). *)

(** {1 For tests and diagnostics} *)

val last_seq : t -> int
val pending_for_host : t -> int
