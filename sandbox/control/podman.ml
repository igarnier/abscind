(* Running podman, and waiting no longer than a deadline. *)

open Helpers
open Context

(* --- Podman --------------------------------------------------------------- *)

(* [podman ARGS], returning its stdout, or its stderr as the error. *)
let podman ctx ?stdin args =
  let err = Buffer.create 256 in
  try
    Ok
      (Eio.Process.parse_out ctx.mgr Eio.Buf_read.take_all
         ?stdin:(Option.map Eio.Flow.string_source stdin)
         ~stderr:(Eio.Flow.buffer_sink err) ("podman" :: args))
  with Eio.Exn.Io _ as e ->
    let message = String.trim (Buffer.contents err) in
    Error (if message = "" then Printexc.to_string e else message)

(* Podman says what went wrong only in words (its exit status is 125 for
   all of these), so its words are looked for, here alone: those of 6.2's
   binary. "already in use" by itself is also a taken port's error. The last
   one is in the binary too; whether [run] can give it is not known, and it
   is here because to miss a taken name is the worse mistake (put_sandbox). *)
let name_in_use e =
  (contains e "container name" && contains e "is already in use")
  || contains e "that name is already in use"
  || contains e "container already exists"

let already_connected e = contains e "already connected to network" || contains e "network is already connected"

(* [f ()] by [deadline], on control's clock; else [`Timeout]. *)
let by ctx ~deadline f =
  let left = deadline -. Eio.Time.now ctx.clock in
  if left <= 0. then Error `Timeout
  else match Eio.Time.with_timeout_exn ctx.clock left f with r -> r | exception Eio.Time.Timeout -> Error `Timeout

(* For [timeout] in the container: the whole seconds left, at least 1. *)
let seconds_left (ctx : _ ctx) ~deadline =
  string_of_int (max 1 (int_of_float (Float.ceil (deadline -. Eio.Time.now ctx.clock))))
