(** What control asks of a sandbox's agentd: requests and event streams (http
    mode), and whether a turn is in progress (relay mode). *)

(** {1 http mode} *)

val agentd_target : _ Context.ctx -> Spec.Name.t -> (int * string, string) result
(** The port and the token of a running sandbox in http mode. *)

val agentd_call :
  _ Context.ctx -> port:int -> token:string -> Http.Method.t -> string -> string option -> Http.Status.t * string
(** A plain request: the whole response, read at once. Not bounded in time.
    Raises what the connection does, and [Eio.Buf_read.Buffer_limit_exceeded]
    for a response over 16 MiB. *)

type agentd_events =
  | Plain of Http.Status.t * string * string  (** Status, content-type, body. *)
  | Events of Eio.Buf_read.t * (unit -> unit)  (** The stream, and its release. *)

val max_agentd_event : int
(** An event's bound, from its first line to its blank line. *)

val agentd_events :
  _ Context.ctx ->
  conn_sw:Eio.Switch.t ->
  port:int ->
  token:string ->
  ?last_event_id:string ->
  string ->
  (agentd_events, string) result
(** agentd's event stream, asked for first, so that its status reaches the
    client. With [Events], the caller calls the release when it is done;
    [conn_sw]'s end does it otherwise. *)

exception Event_too_long

val copy_agentd_events : _ Context.ctx -> name:Spec.Name.t -> Eio.Buf_read.t -> Eio.Buf_write.t -> unit
(** Event by event, as chunks, until agentd's stream ends. Raises
    {!Event_too_long}, without the last chunk, and what a client gone or
    stalled does ({!Flush_deadline}). *)

(** {1 relay mode} *)

val status_bound : float
(** How long, in seconds, agentd may take to answer its status where the
    caller has no deadline of its own. *)

val turn_in_progress :
  _ Context.ctx -> deadline:float -> Spec.Name.t -> (bool, [> `Timeout | `Agentd of string ]) result
(** From agentd's status, through [podman exec], by [deadline] on control's
    clock ([`Timeout]). [`Agentd]: it could not be read, and why. *)
