(** The answers that stream: the sandboxes' events, and a container's logs. *)

val streaming_response : string -> Http.Response.t
(** The head of a chunked answer of that content type. *)

val valid_nanos : string -> bool
(** A Last-Event-ID that {!events_stream} takes. *)

val events_stream :
  _ Context.ctx ->
  selected:(string option -> (string * string) list -> bool) ->
  last_event_id:string option ->
  Eio.Buf_write.t ->
  unit
(** GET /v1/events, for the sandboxes whose key and labels are [selected]: the
    record of each, a "synced" event, then the changes, each with the record
    as it is when sent. Until Podman's events end, or the client is too slow
    for control's own changes (the last chunk is then written), or it is gone
    or stalled (that raises). *)

val valid_since : string -> bool
(** A [since] that is safe to give to [podman logs]. *)

val logs_stream :
  _ Context.ctx -> name:Spec.Name.t -> follow:bool -> since:string option -> tail:int option -> Eio.Buf_write.t -> unit
(** [podman logs], stdout and stderr together, until it ends (the last chunk
    is then written), or the client is gone or takes nothing for 30 s (that
    raises, as for {!events_stream}): its [podman logs] ends with it. Either is
    noticed when there is something to write. [since] must be {!valid_since}. *)
