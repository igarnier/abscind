(* Setting a sandbox aside, and taking it up again. *)

open Helpers
open Context
open Podman
open Sandbox
open Policy
open Proxy
open Http_api
open Agentd

(* --- Suspend and resume (A5) ------------------------------------------------

   POST /v1/sandboxes/ID/suspend?mode=stop|pause[&force=1] sets a sandbox
   aside: stop (the default) stops its container, volumes kept, memory
   freed, surviving restarts; pause freezes it (podman pause), memory and
   processes kept, resumed with no reload. Refused during a turn unless
   forced. POST …/resume starts or unpauses it: the same container, on
   its image. Both idempotent; the record's [suspended] says how it was
   set aside (written before, so Podman's event already carries it, and shown
   only while the container does not run).

   A podman command that hangs (Podman.Hung) leaves:
   - of a suspend, the file [suspended]: the record says running if the
     container still runs, and suspend can be asked again;
   - of a resume, what was there before it, as both files go only once agentd
     is ready: [suspended], and [starting] from a start on, which keeps a
     container whose agentd was not seen ready from reading as running. *)

let stop ctx (name : Spec.Name.t) = podman ctx ~waits:10. [ "stop"; "--time"; "10"; (name :> string) ]

let creation_unfinished s =
  conflict ~reason:"creation_unfinished"
    "the sandbox's creation did not finish: PUT it again (its volumes are kept), or delete it" s

let suspend_route (ctx : _ ctx) uri (name : Spec.Name.t) =
  let force = query_flag uri "force" in
  match suspension_of_text (Option.value (Uri.get_query_param uri "mode") ~default:"stop") with
  | None -> respond_error `Bad_request "mode: stop or pause"
  | Some mode -> (
    with_lock ctx name @@ fun () ->
    with_sandbox ctx name @@ function
    | { starting = Some (Create _); _ } as s -> creation_unfinished s
    (* Already so: the same answer (a client may repeat itself). Not after a
       resume that did not finish, whose container may run. *)
    | s when s.starting = None && s.suspended = Some mode && s.state = (match mode with Stop -> Exited | Pause -> Paused) ->
        respond_json (sandbox_json s)
    (* Paused, and not marked so (by hand, or by a pause that then failed): marked
       below. A resume that did not finish reads as exited. *)
    | s when mode = Pause && not (List.mem s.state [ Running; Paused ]) ->
        conflict ~reason:"not_running" ("only a running sandbox can be paused; it is " ^ state_text s.state) s
    | s when not (List.mem s.state [ Running; Paused; Exited ]) -> not_running s
    | s -> (
        let busy =
          if force || s.state <> Running || s.mode <> Relay then Ok false
          else turn_in_progress ctx ~deadline:(Eio.Time.now ctx.clock +. status_bound) name
        in
        match busy with
        | Error (`Agentd e) -> respond_error `Bad_gateway e
        (* The lock is held: an agentd that never answers must not keep it. *)
        | Error `Timeout ->
            respond_error `Bad_gateway
              (Printf.sprintf "agentd's status: no answer within %g s (force=1 to suspend anyway)" status_bound)
        | Ok true -> conflict ~reason:"turn_in_progress" "a turn is in progress (force=1 to suspend anyway)" s
        | Ok false -> (
            match write_private (suspended_file ctx name) (suspension_text mode) with
            | Error e -> respond_error `Internal_server_error ("suspend: " ^ e)
            | Ok () ->
            let result =
              match (mode, s.state) with
              (* Already so. *)
              | Pause, Paused -> Ok ""
              | Pause, _ -> podman ctx [ "pause"; (name :> string) ]
              | Stop, Exited when s.starting = None -> Ok ""
              (* Stopping a frozen container: thawed first. *)
              | Stop, Paused -> Result.bind (podman ctx [ "unpause"; (name :> string) ]) (fun _ -> stop ctx name)
              (* Running, or left by a resume that did not finish. *)
              | Stop, _ -> Result.bind (stop ctx name) (fun out -> Result.map (fun () -> out) (remove_starting ctx name))
            in
            match result with
            | Error e ->
                (* As it was. *)
                (match s.suspended with
                | None -> ( try Sys.remove (suspended_file ctx name) with Sys_error _ -> ())
                | Some before ->
                    Result.iter_error
                      (fun e -> Logs.warn (fun m -> m "%s: the suspension not put back: %s" (name :> string) e))
                      (write_private (suspended_file ctx name) (suspension_text before)));
                respond_error `Internal_server_error e
            | Ok _ ->
                Logs.info (fun m -> m "%s: suspended (%s)" (name :> string) (suspension_text mode));
                Changes.changed name;
                respond_sandbox ctx name)))

let resume_route (ctx : _ ctx) (name : Spec.Name.t) =
  let ( let* ) = Result.bind in
  let failed r = Result.map_error (fun e -> `Failed e) r in
  (* Once it runs: not set aside any more. While it runs the file isn't shown,
     but a later crash would read as a suspension. *)
  let forget_suspension () =
    Result.iter_error
      (fun e -> Logs.warn (fun m -> m "%s: the suspension not removed: %s" (name :> string) e))
      (Files.remove (suspended_file ctx name))
  in
  let check_ca () =
    Option.iter
      (fun present -> ignore (check_sandbox_ca ctx ~present ~state:Running name))
      (Ca.read (Ca.cert_file (ca_dir ctx)))
  in
  (* After a start that failed or hung: stopped, so that the sandbox is as this
     call found it, and no longer half started. If the stop fails too, the file
     stays, and the next resume or suspend stops the container. *)
  let undo_start () =
    let not_done e = Logs.warn (fun m -> m "%s: not stopped after a failed resume: %s" (name :> string) e) in
    match
      let* _ = stop ctx name in
      remove_starting ctx name
    with
    | Ok () -> ()
    | Error e | (exception Hung e) -> not_done e
  in
  let start s =
    (* The present CA, if it uses it: the start mounts the copy again. One that
       cannot be written leaves the old one, and "ca-replaced" if it is another
       CA's. Checked before the start, whose events already show the record
       without the problem: a client acts on it. *)
    let copy = sandbox_ca_file ctx name in
    if Sys.file_exists copy then
      Result.iter_error (fun e -> Logs.warn (fun m -> m "%s: %s" (name :> string) e)) (Ca.copy ~dir:(ca_dir ctx) copy);
    check_ca ();
    (* Left by a resume that did not finish: it may run. *)
    let* _ = if s.starting = None then Ok "" else failed (stop ctx name) in
    let* () = failed (write_starting ctx name Resume) in
    let since = Unix.gettimeofday () in
    match
      let* _ = failed (podman ctx [ "start"; (name :> string) ]) in
      let* () = Lifecycle.wait_ready ctx ~since name in
      failed (remove_starting ctx name)
    with
    | Ok () -> Ok ()
    | Error _ as e ->
        undo_start ();
        e
    | exception (Hung _ as e) ->
        undo_start ();
        Changes.changed name;
        raise e
  in
  with_lock ctx name @@ fun () ->
  with_sandbox ctx name @@ function
  | { starting = Some (Create _); _ } as s -> creation_unfinished s
  (* Nothing to do, but for what a suspend that did not finish left. *)
  | { state = Running; _ } as s ->
      forget_suspension ();
      respond_json (sandbox_json s)
  | s when not (List.mem s.state [ Paused; Exited ]) -> not_running s
  | s -> (
      let result =
        if s.state = Paused then failed (Result.map ignore (podman ctx [ "unpause"; (name :> string) ])) else start s
      in
      match result with
      | Error e ->
          let message =
            match e with `Failed e -> e | `Stopped -> "the container stopped" | `Not_ready -> Lifecycle.not_ready
          in
          Changes.changed name;
          respond_error `Internal_server_error ("resume: " ^ message)
      | Ok () ->
          forget_suspension ();
          Logs.info (fun m -> m "%s: resumed" (name :> string));
          (* Again, for a CA replaced meanwhile. *)
          check_ca ();
          Changes.changed name;
          respond_sandbox ctx name)
