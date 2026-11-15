(** JSON-RPC 2.0 over newline-delimited JSON, as used by ACP.

    The protocol is symmetric: either side may send requests (which get a
    response) and notifications (which do not). {!Peer} implements one end of
    such a connection, and is used unchanged by both the ACP client
    ([Acp_client]) and the ACP agent ([Acp_agent]). The message codec below is
    exposed for testing.

    {2 Deviations from JSON-RPC 2.0}

    - Batches (JSON arrays of messages) are not supported.
    - Invalid input is logged and dropped. The peer is not told: no [-32700]
      (parse error) or [-32600] (invalid request) response is sent.
    - Responses with a [null] id, which the spec uses to report such errors,
      are rejected as invalid. *)

(** {1 Messages} *)

type id = Int of int | String of string
(** A request ID. Outgoing requests use [Int]; both forms are accepted. *)

type error = {
  code : int;
      (** Standard codes: [-32700] parse error, [-32600] invalid request,
          [-32601] method not found, [-32602] invalid params, [-32603]
          internal error. Codes from [-32000] to [-32099] are for
          implementations; this project uses [-32000] for errors returned by
          its handlers and for local failures (closed connection, timeout,
          failed write). *)
  message : string;
  data : Yojson.Safe.t option;  (** Extra information, if any. *)
}
(** The error object of an error response. *)

exception Rpc_error of error
(** A request handler may raise this to answer with exactly this error. *)

type message =
  | Request of { id : id; method_ : string; params : Yojson.Safe.t }
  | Notification of { method_ : string; params : Yojson.Safe.t }
  | Response of { id : id; result : Yojson.Safe.t }
  | Error_response of { id : id; error : error }
(** A decoded message. Absent [params] are represented as [`Null]. *)

val of_json : Yojson.Safe.t -> (message, string) result
(** Decodes one message. The message is classified by which of [id],
    [method], [result] and [error] are present. Fails if [jsonrpc] is not
    ["2.0"], an id is neither an integer nor a string, [method] is not a
    string, or a response has both or neither of [result] and [error]. *)

val to_json : message -> Yojson.Safe.t
(** Encodes one message. [params] is left out when it is [`Null]. *)

(** {1 Connections} *)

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
    once. Each message is written as a whole, under a mutex. *)
module Peer : sig
  type t

  val create :
    sw:Eio.Switch.t ->
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    input:Eio.Buf_read.t ->
    write:(string -> unit) ->
    name:string ->
    t
  (** [create ~sw ~clock ~input ~write ~name] creates a peer that reads
      messages from [input] and writes them with [write]. Nothing is read
      until {!start}, so handlers can be installed first.

      [write] receives one complete message, newline included. If it raises,
      the connection is considered broken (see {!close}). [input]'s maximum
      buffer size bounds the size of an incoming message: a longer line stops
      the read loop and closes the peer. [clock] is used for timeouts, [name]
      in log messages. The read loop and handler fibers belong to [sw]. *)

  val set_request_handler :
    t -> (t -> string -> Yojson.Safe.t -> (Yojson.Safe.t, error) result) -> unit
  (** [set_request_handler t f] answers each incoming request with
      [f t method_ params]: [Ok result] or [Error error] are sent back as
      such. If [f] raises {!Rpc_error}, that error is sent; any other
      exception is logged and answered with [-32603]. Without a handler,
      requests get [-32601]. *)

  val set_notification_handler :
    t -> (t -> string -> Yojson.Safe.t -> unit) -> unit
  (** [set_notification_handler t f] calls [f t method_ params] for each
      incoming notification. Exceptions are logged and otherwise ignored.
      Without a handler, notifications are dropped. *)

  val start : t -> unit
  (** Starts the read loop in a new fiber. It runs until [input] reaches end
      of file or fails, then closes the peer. Call it once. *)

  val request :
    ?timeout:float ->
    t ->
    string ->
    Yojson.Safe.t ->
    (Yojson.Safe.t, error) result
  (** [request t method_ params] sends a request and suspends the calling
      fiber until the matching response arrives, returning its result or
      error.

      Without [timeout], it waits as long as it takes, or until the peer is
      closed. With [timeout] (in seconds), it fails with [-32000] when time
      runs out. The other side is not told, and a response arriving later is
      dropped. Fails at once with [-32000] if the peer is closed. *)

  val notify : t -> string -> Yojson.Safe.t -> (unit, error) result
  (** [notify t method_ params] sends a notification. Fails with [-32000] if
      the peer is closed or the write fails. *)

  val close : t -> unit
  (** Marks the peer as closed: requests waiting for a response fail with
      [-32000] ("JSON-RPC connection closed"), and later calls to {!request}
      and {!notify} fail at once. Idempotent.

      This happens automatically when [input] ends or a write fails. It does
      not close the underlying streams, which belong to the caller, and the
      read loop keeps running until [input] ends. *)

  val is_closed : t -> bool
end
