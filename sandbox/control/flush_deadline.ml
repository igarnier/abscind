(* A flush with a progress deadline, for writes to a peer through an
   [Eio.Buf_write.t] (yayq552c).

   Why no lock is needed around what goes before it: [Eio.Buf_write.string]
   never yields. In Eio 1.x, lib_eio/buf_write.ml, [write_gen] (lines
   226-230) only grows the buffer ([ensure_space], 214-221), blits, and
   [advance_pos] (222-224) calls [wake_writer], a callback that enqueues
   the writer fiber without switching to it. So bytes written by
   consecutive [Buf_write.string] calls, with nothing between them that
   performs an effect, are in the buffer whole, and no other fiber's bytes
   can come between them. Only [flush] waits, and it waits cancellably
   ([Promise.await_exn]); cancelling it leaves no partial write behind,
   since the bytes are already queued. test_websocket's "frames whole
   without a lock (Buf_write.string never yields)" fails if a later Eio
   changes this. *)

exception Stalled

(* A [Buf_write.t] with a count of what was appended to it through
   [string]. [Buf_write.pending_bytes] alone cannot tell progress: with no
   lock, other fibers append while one waits, and pending can rise though
   the peer reads steadily. [appended - pending] is what has left the
   buffer since [create] (less what was pending then, a constant): it only
   grows, and only when bytes are written out. So every append after
   [create] must go through [string]. *)
type t = { w : Eio.Buf_write.t; mutable appended : int }

let create w = { w; appended = 0 }

(* Never yields (see above), so the count is exact. *)
let string t s =
  Eio.Buf_write.string t.w s;
  t.appended <- t.appended + String.length s

let written_out t = t.appended - Eio.Buf_write.pending_bytes t.w

(* Waits until what is in the buffer is written, while the peer takes some
   of it every [idle] seconds: a slow reader is not cut off, one that takes
   nothing for [idle] seconds makes it raise [Stalled]. *)
let flush ~clock ~idle t =
  let rec wait last =
    match
      Eio.Time.with_timeout clock idle (fun () ->
          Eio.Buf_write.flush t.w;
          Ok ())
    with
    | Ok () -> ()
    | Error `Timeout ->
        let now = written_out t in
        if now > last then wait now else raise Stalled
  in
  wait (written_out t)

(* Without a deadline (test clients). *)
let flush_unbounded t = Eio.Buf_write.flush t.w
