(** JSON-RPC 2.0 over newline-delimited JSON, as used by ACP.

    The protocol is symmetric: either side may send requests (which get a
    response) and notifications (which do not). {!Peer} implements one end of
    such a connection, and is used unchanged by both the ACP client
    ([Acp_client]) and the ACP agent ([Acp_agent]). The message codec below is
    exposed for testing.

    {2 Invalid input}

    Input that cannot be used is logged and answered as the spec asks:

    - A line that is not valid JSON gets a [Parse_error] response with a
      [null] id.
    - A message that is not a valid request or notification gets an
      [Invalid_request] response, with the message's id if it has a usable
      one and [null] otherwise.
    - A malformed response is not answered: an error response would read as
      an answer to one of the other side's requests. If its id matches a
      pending {!Peer.request}, that request fails with [Bad_result].
    - An error response with a [null] id (the other side reporting a message
      it could not identify) is logged.

    {2 Deviation from JSON-RPC 2.0}

    Batches (JSON arrays of messages) are not supported. A batch gets a
    single [Invalid_request] response with a [null] id, where the spec
    expects an array of responses. *)

(** {1 Messages} *)

type id = Int of int | String of string | Null
(** A request ID. Outgoing requests use [Int]; all forms are accepted.
    [Null] is what error responses carry when the message they answer has no
    usable id. The spec discourages it in requests, but allows it: such a
    request is answered with a [null] id as well. *)

(** JSON-RPC error objects, as carried by error responses.

    Codes are represented as {!code} values; the integers only appear on the
    wire. Protocols built on JSON-RPC define more codes in the range JSON-RPC
    reserves for implementations: they show up as [Other n], and such a
    protocol should provide its own constructors for them (as [Acp] does). *)
module Error : sig
  type code =
    | Parse_error  (** [-32700]: the message is not valid JSON. *)
    | Invalid_request  (** [-32600]: the message is not a valid request. *)
    | Method_not_found  (** [-32601]: the method is not implemented. *)
    | Invalid_params  (** [-32602]: the parameters are invalid. *)
    | Internal_error  (** [-32603]: the receiver failed unexpectedly. *)
    | Other of int  (** Any other code. *)

  type t = { code : code; message : string; data : Yojson.Safe.t option }
  (** [data] carries extra information, if any. *)

  val int_of_code : code -> int
  (** The code's integer on the wire. *)

  val code_of_int : int -> code
  (** The inverse of {!int_of_code}: the standard codes are recognized, any
      other integer is [Other n]. *)

  val make : ?data:Yojson.Safe.t -> code -> string -> t
  val parse_error : ?data:Yojson.Safe.t -> string -> t
  val invalid_request : ?data:Yojson.Safe.t -> string -> t

  val method_not_found : string -> t
  (** [method_not_found method_] reports that [method_] is not implemented. *)

  val invalid_params : ?data:Yojson.Safe.t -> string -> t
  val internal_error : ?data:Yojson.Safe.t -> string -> t

  val to_string : t -> string
  (** The message followed by the code, for logs. *)

  val to_json : t -> Yojson.Safe.t
  val of_json : Yojson.Safe.t -> (t, string) result
end

exception Rpc_error of Error.t
(** A request handler may raise this to answer with exactly this error. *)

type message =
  | Request of { id : id; method_ : string; params : Yojson.Safe.t }
  | Notification of { method_ : string; params : Yojson.Safe.t }
  | Response of { id : id; result : Yojson.Safe.t }
  | Error_response of { id : id; error : Error.t }
(** A decoded message. Absent [params] are represented as [`Null]. *)

val of_json : Yojson.Safe.t -> (message, string) result
(** Decodes one message. The message is classified by which of [id],
    [method], [result] and [error] are present. Fails if [jsonrpc] is not
    ["2.0"], an id is not an integer, a string or [null], [method] is not a
    string, or a response has both or neither of [result] and [error]. *)

val to_json : message -> Yojson.Safe.t
(** Encodes one message. [params] is left out when it is [`Null]. *)

(** {1 Connections} *)

exception Stalled

val write_in_pieces :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  timeout:float ->
  (string -> unit) ->
  string ->
  unit
(** [write_in_pieces ~clock ~timeout write text] calls [write] on [text] in
    pieces of at most 4096 bytes, in order, and raises [Stalled] if one of
    them is not written within [timeout] seconds: the reader took (less
    than a piece, so in effect) nothing for that long. A slow reader that
    takes a long text bit by bit is not timed out. On [Stalled] or another
    exception, part of [text] may have been written. {!Peer} writes its
    messages so. *)

(** Lines written to a flow from several fibers, one at a time, for a
    writer that may wait (agentd's MCP bridge, the Claude adapter's writes
    to Claude): a lock with no protected section, so a write stays
    cancellable, and {!write_in_pieces}' deadline (yayq552c). *)
module Line_writer : sig
  type t

  exception Broken
  (** An earlier write failed, stalled or was cancelled with part of its
      line maybe sent: no line may follow it. *)

  val create :
    clock:float Eio.Time.clock_ty Eio.Resource.t -> ?timeout:float -> (string -> unit) -> t
  (** [create ~clock ?timeout write]: [write] writes to the flow, [timeout]
      (default 30 s) is {!write_in_pieces}' deadline per piece. *)

  val write : t -> string -> unit
  (** Writes one line (its newline included) whole, after any line being
      written. Raises {!Stalled} if the reader takes nothing for the
      deadline, or whatever [write] raises, or [Cancelled]; then, and on
      every later call, the writer is broken: later calls raise {!Broken}
      without writing. *)

  val is_broken : t -> bool
end

(** One end of a JSON-RPC connection over a pair of byte streams, typically
    a child process's stdin and stdout.

    {2 Concurrency}

    A single read loop reads messages in order. Each incoming request or
    notification is handled in a new fiber, which starts immediately and runs
    until its handler first suspends. So handlers start in arrival order, and
    handlers that never suspend (e.g. ones that only record a notification)
    also complete in that order. Handlers that suspend run concurrently: a
    long request does not hold up the connection.

    {!request} and {!notify} can be called from any number of fibers at
    once. Each message is written whole, by the peer's writer fiber, in
    the order the messages were accepted (see {!create}). *)
module Peer : sig
  type t

  (** Why a {!request} or {!notify} did not succeed. Only [Remote] comes from
      the other side; the rest are local conditions, which are never sent on
      the wire. *)
  type failure =
    | Remote of Error.t  (** The other side answered with this error. *)
    | Closed  (** The connection is closed (see {!close}). *)
    | Timed_out  (** No answer before the [timeout] of {!request}. *)
    | Write_failed
        (** A write failed or made no progress (see {!create}); the peer is
            now closed. *)
    | Bad_result of string
        (** The answer was unusable. The peer reports this for a malformed
            response; the layers above, which decode results, use it for a
            result they cannot use (e.g. a missing field). *)

  val string_of_failure : failure -> string
  (** A one-line description, for logs and user-facing messages. *)

  val create :
    ?write_timeout:float ->
    sw:Eio.Switch.t ->
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    input:Eio.Buf_read.t ->
    write:(string -> unit) ->
    name:string ->
    unit ->
    t
  (** [create ~sw ~clock ~input ~write ~name ()] creates a peer that reads
      messages from [input] and writes them with [write]. Nothing is read
      until {!start}, so handlers can be installed first.

      Messages are written by one fiber of the peer's, in the order they
      were accepted, from a queue of at most 16 messages; a sender waits
      while it is full. [write] receives each message (newline included) in
      pieces of at most 4096 bytes, in order, never two at once. If it
      raises, or a piece is not written within [write_timeout] seconds
      (default 30: the other side took nothing for that long), the
      connection is broken: what is queued is dropped, nothing more is
      written, and the peer is closed with [Write_failed] for the requests
      waiting for an answer.

      [input]'s maximum buffer size bounds the size of an incoming message:
      a longer line stops the read loop and closes the peer. [clock] is used
      for timeouts, [name] in log messages. The read loop, the writer and
      handler fibers belong to [sw]; the writer is a daemon, so lines still
      queued when [sw] finishes are lost: see {!flush}. *)

  val set_request_handler :
    t -> (t -> string -> Yojson.Safe.t -> (Yojson.Safe.t, Error.t) result) -> unit
  (** [set_request_handler t f] answers each incoming request with
      [f t method_ params]: [Ok result] or [Error error] are sent back as
      such. If [f] raises {!Rpc_error}, that error is sent; any other
      exception is logged and answered with {!Error.Internal_error}. Without
      a handler, requests get {!Error.Method_not_found}. *)

  val set_notification_handler :
    t -> (t -> string -> Yojson.Safe.t -> unit) -> unit
  (** [set_notification_handler t f] calls [f t method_ params] for each
      incoming notification. Exceptions are logged and otherwise ignored.
      Without a handler, notifications are dropped. *)

  val start : t -> unit
  (** Starts the read loop in a new fiber. It runs until [input] reaches end
      of file or fails, or a message cannot be handled at all (nested too
      deeply to parse), then closes the peer.
      @raise Invalid_argument if it was started already. *)

  val request :
    ?timeout:float ->
    ?on_result:(Yojson.Safe.t -> unit) ->
    t ->
    string ->
    Yojson.Safe.t ->
    (Yojson.Safe.t, failure) result
  (** [request t method_ params] sends a request and suspends the calling
      fiber until the matching response arrives, returning its result, or
      [Remote error] for an error response.

      Without [timeout], it waits as long as it takes, or until the peer is
      closed ([Closed], or [Write_failed] after a failed write). With
      [timeout] (in seconds), it fails with [Timed_out] when time runs out,
      counting the time the request waits in the queue. Fails at once with
      [Closed] if the peer is already closed.

      If the caller stops waiting (timeout, cancellation, closed peer)
      before the writer has begun the request, the request is not sent.
      Once begun it is sent whole; the other side is not told, and a
      response arriving later is dropped.

      [on_result], given a successful result, runs in the read loop as the
      response is read, before the next message from the other side is
      dispatched and before the caller resumes: what it records is in place
      for a notification sent right after the response. It must not block;
      an exception it raises is logged. It does not run for an error
      response, nor for a response that comes after the caller stopped
      waiting. *)

  val notify : t -> string -> Yojson.Safe.t -> (unit, failure) result
  (** [notify t method_ params] queues a notification. [Ok ()] means it was
      accepted, not that it was written: a later write failure closes the
      peer instead (see {!create}). Fails with [Closed], or [Write_failed]
      once a write has failed. *)

  val flush : ?timeout:float -> t -> (unit, failure) result
  (** [flush t] waits until every message accepted so far has been written:
      [Ok ()], or [Write_failed] if a write failed, or [Timed_out] after
      [timeout] seconds. Call it before ending [sw] or the process when the
      last messages matter, such as the answer to the last request. *)

  val settle : ?timeout:float -> t -> (unit, failure) result
  (** [settle t] also waits for the requests being handled: until each has its
      answer, and every message accepted is written. The results are
      {!flush}'s. A request that arrives meanwhile is waited for too. On a
      closed peer, or once it closes, the handlers are not waited for, since
      their answers cannot be sent. Not from a request's handler, which would
      wait for itself. *)

  val close : t -> unit
  (** Marks the peer as closed: requests waiting for a response fail with
      [Closed], and so do later calls to {!request} and {!notify}.
      Idempotent.

      This happens automatically when [input] ends or a write fails. Messages
      already accepted are still written, unless a write failed. It does
      not close the underlying streams, which belong to the caller, and the
      read loop keeps running until [input] ends. *)

  val is_closed : t -> bool

  val await_closed : t -> unit
  (** Suspends the calling fiber until the peer is closed, for whatever
      reason: {!close}, the end of [input] (the other side went away), or a
      failed write. Returns at once if it already is. *)
end
