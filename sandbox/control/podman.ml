(* Running podman, never without a limit. *)

open Helpers
open Context

(* --- Podman --------------------------------------------------------------- *)

exception Hung of string

(* The command's words, without its arguments, which can hold what a spec
   gave: "rm", "network connect". *)
let subcommand = function
  | (("container" | "image" | "network" | "secret" | "volume") as group) :: command :: _ -> group ^ " " ^ command
  | command :: _ -> command
  | [] -> ""

(* How long podman has to end by itself once it is told to: 104 of 104 runs
   of [podman run] stopped midway did (podman 6.2.0, without a network), and
   left nothing that [rm --force] did not remove. *)
let grace = 5.0

let run ctx ?stdin ?(waits = 0.) args =
  let limit = ctx.podman_deadline +. waits in
  match Limited.run ctx.mgr ~clock:ctx.clock ~limit ~grace ?stdin ("podman" :: args) with
  | r -> r
  | exception Limited.Late ->
      let e = Printf.sprintf "podman %s did not end within %g s" (subcommand args) limit in
      Logs.err (fun m -> m "%s: stopped" e);
      raise (Hung e)

let podman ctx ?stdin ?waits args = Result.map_error (fun (f : Limited.failure) -> f.message) (run ctx ?stdin ?waits args)

(* By the status alone, as podman-image-exists(1) and the two others have it: 0,
   1, and 125 for an error. Not by stderr, where warnings go too. The pipeline
   reads it the same way (Pipeline_state.exists_of_status). *)
let exists ctx kind name =
  let group = match kind with `Image -> "image" | `Network -> "network" | `Volume -> "volume" in
  match run ctx [ group; "exists"; name ] with
  | Ok _ -> Ok true
  | Error { exited = Some 1; _ } -> Ok false
  | Error f -> Error (Printf.sprintf "looking for the %s %s: %s" group name f.message)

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

let podman_by ctx ~deadline ?stdin args =
  by ctx ~deadline (fun () ->
      let err = Buffer.create 256 in
      try
        Ok
          (Eio.Process.parse_out ctx.mgr Eio.Buf_read.take_all
             ?stdin:(Option.map Eio.Flow.string_source stdin)
             ~stderr:(Eio.Flow.buffer_sink err) ("podman" :: args))
      with Eio.Exn.Io _ as e ->
        let message = String.trim (Buffer.contents err) in
        Error (`Failed (if message = "" then Printexc.to_string e else message)))
