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
   set aside (written before, so Podman's event already carries it). *)

let suspended_file ctx name = Filename.concat (sandbox_dir ctx name) "suspended"

(* agentd's readiness line, printed after [since] (epoch seconds). *)
let wait_ready (ctx : _ ctx) name ~since =
  let rec wait n =
    (* Whole seconds: every Podman reads them; the old run's line is older. *)
    match podman ctx [ "logs"; "--since"; Printf.sprintf "%.0f" (Float.of_int (truncate since)); name ] with
    | Ok out when contains out "AGENTD_READY" -> Ok ()
    | _ when n = 0 -> Error "agentd did not become ready within 15s"
    | _ -> (
        match podman ctx [ "inspect"; "--format"; "{{.State.Running}}"; name ] with
        | Ok "true\n" | Ok "true" ->
            Eio.Time.sleep ctx.clock 0.2;
            wait (n - 1)
        | _ -> Error "the container stopped")
  in
  wait 75

let suspend_route (ctx : _ ctx) uri name =
  let force = query_flag uri "force" in
  let conflict ~reason message s =
    respond_json ~status:`Conflict
      (`Assoc [ ("error", `String message); ("reason", `String reason); ("sandbox", sandbox_json s) ])
  in
  match suspension_of_text (Option.value (Uri.get_query_param uri "mode") ~default:"stop") with
  | None -> respond_error `Bad_request "mode: stop or pause"
  | Some mode -> (
    with_lock ctx name @@ fun () ->
    match find_sandbox ctx name with
    | Error e -> respond_error `Internal_server_error e
    | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
    (* Already so: the same answer (a client may repeat itself). *)
    | Ok (Some s) when s.suspended = Some mode && s.state = (match mode with Stop -> Exited | Pause -> Paused) ->
        respond_json (sandbox_json s)
    | Ok (Some s) when mode = Pause && s.state <> Running ->
        conflict ~reason:"not_running" ("only a running sandbox can be paused; it is " ^ state_text s.state) s
    | Ok (Some s) when not (List.mem s.state [ Running; Paused; Exited ]) ->
        conflict ~reason:"not_running" ("the sandbox is " ^ state_text s.state) s
    | Ok (Some s) -> (
        let busy =
          if force || s.state <> Running || s.mode <> Relay then Ok false else turn_in_progress ctx name
        in
        match busy with
        | Error e -> respond_error `Bad_gateway e
        | Ok true -> conflict ~reason:"turn_in_progress" "a turn is in progress (force=1 to suspend anyway)" s
        | Ok false -> (
            match write_private (suspended_file ctx name) (suspension_text mode) with
            | Error e -> respond_error `Internal_server_error ("suspend: " ^ e)
            | Ok () ->
            let result =
              match (mode, s.state) with
              (* Paused outside control: already so. *)
              | Pause, Paused -> Ok ""
              | Pause, _ -> podman ctx [ "pause"; name ]
              | Stop, Exited -> Ok ""
              (* Stopping a frozen container: thawed first. *)
              | Stop, Paused -> Result.bind (podman ctx [ "unpause"; name ]) (fun _ -> podman ctx [ "stop"; "--time"; "10"; name ])
              | Stop, _ -> podman ctx [ "stop"; "--time"; "10"; name ]
            in
            match result with
            | Error e ->
                (try Sys.remove (suspended_file ctx name) with Sys_error _ -> ());
                respond_error `Internal_server_error e
            | Ok _ -> (
                Logs.info (fun m -> m "%s: suspended (%s)" name (suspension_text mode));
                Changes.changed name;
                match find_sandbox ctx name with
                | Ok (Some s) -> respond_json (sandbox_json s)
                | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
                | Error e -> respond_error `Internal_server_error e))))

let resume_route (ctx : _ ctx) name =
  with_lock ctx name @@ fun () ->
  let current () =
    match find_sandbox ctx name with
    | Ok (Some s) -> respond_json (sandbox_json s)
    | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
    | Error e -> respond_error `Internal_server_error e
  in
  match find_sandbox ctx name with
  | Error e -> respond_error `Internal_server_error e
  | Ok None -> respond_error `Not_found ("no sandbox " ^ name)
  (* Running and not set aside: nothing to do. *)
  | Ok (Some s) when s.state = Running && s.suspended = None -> respond_json (sandbox_json s)
  | Ok (Some s) when not (List.mem s.state [ Running; Paused; Exited ]) ->
      respond_json ~status:`Conflict
        (`Assoc
          [
            ("error", `String ("the sandbox is " ^ state_text s.state)); ("reason", `String "not_running");
            ("sandbox", sandbox_json s);
          ])
  | Ok (Some s) -> (
      (* Cleared first: the events of the start already show it running. *)
      (try Sys.remove (suspended_file ctx name) with Sys_error _ -> ());
      let since = Unix.gettimeofday () in
      let check_ca () =
        Option.iter
          (fun present -> ignore (check_sandbox_ca ctx ~present ~state:Running name))
          (Ca.read (Ca.cert_file (ca_dir ctx)))
      in
      let result =
        match s.state with
        | Paused -> Result.map ignore (podman ctx [ "unpause"; name ])
        | Exited ->
            (* The present CA, if it uses it: the start mounts the copy
               again. One that cannot be written leaves the old one, and
               "ca-replaced" if it is another CA's. Checked before the start,
               whose events already show the record without the problem: a
               client acts on it. *)
            let copy = sandbox_ca_file ctx name in
            if Sys.file_exists copy then
              Result.iter_error (fun e -> Logs.warn (fun m -> m "%s: %s" name e)) (Ca.copy ~dir:(ca_dir ctx) copy);
            check_ca ();
            Result.bind (podman ctx [ "start"; name ]) (fun _ -> wait_ready ctx name ~since)
        | _ -> Ok ()
      in
      match result with
      | Error e ->
          (* Still set aside, not crashed: the client may retry. *)
          Option.iter
            (fun mode ->
              Result.iter_error
                (fun e -> Logs.warn (fun m -> m "%s: the suspension not kept: %s" name e))
                (write_private (suspended_file ctx name) (suspension_text mode)))
            s.suspended;
          Changes.changed name;
          respond_error `Internal_server_error ("resume: " ^ e)
      | Ok () ->
          Logs.info (fun m -> m "%s: resumed" name);
          (* Again, for a CA replaced meanwhile. *)
          check_ca ();
          Changes.changed name;
          current ())
