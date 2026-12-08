(** Whether a sandbox's agent is busy, read live from its agentd: one read,
    under one bound, without the sandbox's lock. What cannot be read is
    unknown, never "not busy". *)

type activity = {
  turn : bool;
  relay : (string * Yojson.Safe.t list * int) option;
      (** The channel, the unanswered prompts' ids and the last seq, of one
          moment (wsc4z3wx); all or none: an image from before does not say. *)
  terminals : int;
  processes : int;
}

type busy_read =
  | Busy_exited  (** Nothing runs. *)
  | Busy_unknown
      (** Paused, http mode, creating, deleting, or a read that failed, timed
          out or did not settle. *)
  | Busy_known of activity

val read_busy : _ Context.ctx -> Sandbox.sandbox -> busy_read

val busy_fields : busy_read -> (string * Yojson.Safe.t) list
(** [busy] and [activity], for the API. *)
