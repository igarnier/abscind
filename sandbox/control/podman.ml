(* Running podman, and waiting no longer than a deadline. *)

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

(* [f ()] by [deadline], on control's clock; else [`Timeout]. *)
let by ctx ~deadline f =
  let left = deadline -. Eio.Time.now ctx.clock in
  if left <= 0. then Error `Timeout
  else match Eio.Time.with_timeout_exn ctx.clock left f with r -> r | exception Eio.Time.Timeout -> Error `Timeout
