(** Writes to a peer through an [Eio.Buf_write.t], appended whole and
    flushed with a progress deadline (yayq552c). See flush_deadline.ml for
    why no lock is needed around the appends. *)

exception Stalled
(** The peer took nothing of what is pending for the deadline's seconds. *)

type t
(** A [Buf_write.t] whose appends are counted, so that progress is what has
    left the buffer, however many fibers append meanwhile. Abstract: every
    append after {!create} must go through {!string}, or progress would
    seem to go backwards and a healthy peer stall. *)

val create : Eio.Buf_write.t -> t
(** After this, append to the writer only through the result. *)

val string : t -> string -> unit
(** Appends, whole; never yields. *)

val flush : clock:float Eio.Time.clock_ty Eio.Resource.t -> idle:float -> t -> unit
(** Waits until what is pending is written, while the peer takes some of it
    every [idle] seconds; raises {!Stalled} once it takes nothing for
    [idle] seconds. Cancellable. *)

val flush_unbounded : t -> unit
(** [Buf_write.flush], with no deadline (test clients). *)
