(** WebSocket (RFC 6455), for the attach route: the server's handshake, and
    connections in either role. A client is here for tests and checks. No
    extension and no subprotocol is negotiated. *)

(** {1 The server's handshake} *)

val is_upgrade : Http.Request.t -> bool
(** Whether a request asks for a WebSocket at all. *)

val handshake :
  Http.Request.t ->
  (Http.Response.t, [> `Bad_request | `Method_not_allowed | `Upgrade_required ] * string) result
(** The 101 response, or a refusal: a status and a message. *)

val refusal_headers : [> `Upgrade_required ] -> (string * string) list
(** The headers of a refusal: the version we speak, if that was the reason. *)

exception Connection_done
(** After a WebSocket, the HTTP connection carries nothing else: a handler
    raises this at the end, so that the server drops the connection, and the
    server's [on_error] ignores it. *)

val accept_key : string -> string
val valid_key : string -> bool
(** For tests: the answer to a Sec-WebSocket-Key, and whether one is 16
    bytes in base64. *)

(** {1 Connections} *)

type role = Server | Client
type t

type message = Text of string  (** Valid UTF-8, when received. *) | Binary of string

type ended =
  | Closed_by_peer of int option * string  (** Its close frame's code and reason. *)
  | Closed_by_us of int * string  (** The peer broke a rule. *)
  | Transport_ended

val create :
  ?max_message:int ->
  ?clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?write_timeout:float ->
  role ->
  Eio.Buf_read.t ->
  Eio.Buf_write.t ->
  t
(** [max_message]: bytes, 16 MiB by default. [clock]: a frame's write fails
    once the peer has taken nothing of it for [write_timeout] seconds (30 by
    default); without it, a write has no deadline. *)

val receive : t -> (message, ended) result
(** The next message, its fragments put together, answering pings and the
    close handshake on the way; [Error] once the connection has ended. A peer
    that breaks a rule gets a close frame with the matching code (1002
    protocol error, 1007 invalid UTF-8, 1009 too big). No deadline on the
    wait. For one fiber at a time. *)

exception Closed
(** Nothing can be sent any more: a close frame was, the connection has
    ended, or an earlier write failed. *)

exception Write_stalled
(** The peer took nothing of a frame for [write_timeout] seconds. *)

val send_text : t -> string -> unit
val send_binary : t -> string -> unit
(** One frame, flushed; several fibers may send. Raise {!Closed},
    {!Write_stalled}, or what the transport does; after either of the last
    two, or a cancellation, nothing more can be sent. [send_text] does not
    check that its text is UTF-8. *)

val close : ?code:int -> ?reason:string -> t -> unit
(** Sends a close frame, if none was sent: 1000 by default. Does not wait for
    the peer's, nor close the transport. A failure is ignored, but not a
    cancellation. [reason]: at most 123 bytes, which nothing checks (a longer
    one makes a frame that breaks the protocol). *)

(** {1 For tests: UTF-8, byte by byte} *)

type utf8

val utf8_start : unit -> utf8

val utf8_feed : utf8 -> int -> bool
(** [false]: no valid text goes on with that byte. *)

val utf8_complete : utf8 -> bool
(** Whether the text may end here. *)

(** {1 A client, for tests and checks} *)

module Client : sig
  val connect :
    sw:Eio.Switch.t ->
    _ Eio.Net.stream_socket ->
    host:string ->
    resource:string ->
    headers:(string * string) list ->
    (t, string * string) result
  (** Opens a WebSocket over a connected flow. A refused upgrade comes back
      as its status line and body. Writes have no deadline. *)
end
