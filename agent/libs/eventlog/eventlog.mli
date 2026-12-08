(** Append-only, per-session event logs with sequence numbers and replay. In
    memory, without a limit. For a single domain. *)

type event = private {
  seq : int;  (** From 1, without a gap, in its session. *)
  ts : int;  (** Milliseconds since the epoch. *)
  session_id : string;
  kind : string;
  fields : (string * Yojson.Safe.t) list;
}

val to_json : event -> Yojson.Safe.t
(** [seq], [ts], [sessionId], [type] (the kind), then the fields. *)

type t

val create : unit -> t

val append : t -> session_id:string -> kind:string -> fields:(string * Yojson.Safe.t) list -> event
(** Kept, then given to the session's subscribers. *)

val subscribe : t -> session_id:string -> after:int -> event list * event Eio.Stream.t
(** The events whose number is over [after], oldest first, and the stream of
    the next ones. Both are taken at once: no event falls between them. The
    stream has no limit: {!unsubscribe} when done. *)

val unsubscribe : t -> session_id:string -> event Eio.Stream.t -> unit
