(** Server-Sent Events framing.

    Produces the text of a [text/event-stream] response, as specified by the
    WHATWG HTML standard ("Server-sent events"). A stream is a sequence of
    events, each made of [field: value] lines and ended by a blank line.
    [agentd] uses it for [GET /v1/sessions/:id/events].

    This module only formats text; writing it to the connection, flushing,
    and deciding when to send a keepalive are up to the caller. *)

val content_type : string
(** ["text/event-stream"], the [Content-Type] of an event stream response. *)

val event : ?id:int -> ?event:string -> string -> string
(** [event ?id ?event data] is one complete event, blank line included.

    @param id
      sent as the [id] field. A client remembers the last ID it received
      and sends it as the [Last-Event-ID] header when it reconnects, so the
      server can resume after it. [agentd] uses the event log's sequence
      number.
    @param event
      the event type, sent as the [event] field. Without it, clients treat
      the event as a ["message"].

    [data] is split on ['\n'] into one [data:] line per line; the client
    joins them back with ['\n']. An empty [data] gives a single empty
    [data:] line.

    Only ['\n'] is handled. SSE also treats ['\r'] as a line break, which
    would break the framing. Compact JSON, such as the output of
    [Yojson.Safe.to_string], has none: control characters inside strings are
    escaped.
    @raise Invalid_argument
      if [data] has a ['\r'], or the [event] name any line break. *)

val keepalive : string
(** A comment line followed by a blank line. Clients ignore it; sending it
    periodically keeps proxies and load balancers from closing an idle
    stream. *)
