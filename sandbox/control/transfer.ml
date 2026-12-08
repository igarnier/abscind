(* Code in and out of a sandbox, by git: export, import, and the state of its
   repository. *)

open Helpers
open Context
open Podman
open Sandbox
open Http_api
open Agentd
open Streams

(* --- Export (A3) ---------------------------------------------------------------

   GET /v1/sandboxes/ID/export?ref=R[&base=B][&commitDirty=tracked|all&message=M][&force=1]:
   a git bundle of R (of B..R with a base), made in the sandbox by git, as
   the agent's user; the client checks it and pushes it with its own
   credential, which never enters the sandbox. With commitDirty, what is
   not committed is committed first (tracked: git add -u, the tracked
   files' changes only; all, or 1: git add -A, untracked files included; a
   commit only if something is staged), hooks disabled. Refused with 409 during a turn
   (agentd's status), or with commitDirty when HEAD is not on R.
   force=1 skips agentd's status, on purpose both when it says a turn is in
   progress and when it cannot be read (no 502 then): so that the work can
   leave a sandbox whose turn never ends. With commitDirty, the commit then
   runs beside an agent that may be writing files or running git (see the
   README); without it, only what is committed is bundled. *)

(* Git names we pass on: a conservative set, never an option, no "..". *)
let valid_git_name s =
  s <> "" && String.length s <= 200 && s.[0] <> '-' && s.[0] <> '/'
  && String.for_all (fun c -> Spec.is_alnum c || String.contains "._/-" c) s
  && not (contains s "..")
  && not (String.ends_with ~suffix:"/" s || String.ends_with ~suffix:".lock" s)

let workspace = "/workspace"

(* [git ARGS] in the sandbox, as its user, in the workspace. *)
let sandbox_git ctx ?stdin (name : Spec.Name.t) args =
  podman ctx ?stdin ([ "exec"; "-i"; "--user"; "agent"; "--workdir"; workspace; (name :> string); "git" ] @ args)

type commit_dirty = No_commit | Tracked | All

(* --- Transfers (rypn4hjq) ----------------------------------------------------

   Export and import carry a bundle between a client and a sandbox. What
   the client paces (its upload, its download) is done on control's side,
   with a file in STATE/transfer, outside the sandbox's lock, so that a slow
   client never holds off a delete or a suspend. What runs in the sandbox
   (git, the copies in and out) is done under the lock, by one deadline
   (--transfer-deadline, 120 s by default) kept on control's side: that is
   what guarantees the lock's release, also when the container is frozen
   or a podman exec never returns. In the container, each command also
   runs under [timeout -s KILL] for the time left, a courtesy that stops
   the process there (git, not what git started: a filter's children may
   go on).

   One transfer per sandbox at a time (409 transfer_in_progress), so that
   control's disk holds at most one bundle per sandbox, bounded by
   --max-import or --max-export.

   A client that stalls is dropped after --transfer-idle seconds (30 by
   default), its slot freed: so a stopped client never holds one. The two
   sides differ. An upload's bound is a true idle bound: any bytes read
   reset it. A download is sent in chunks of {!export_chunk} bytes, each
   flushed under Flush_deadline, whose progress is what the connection's
   socket takes; the kernel may take a chunk only once it has room for
   most of it, so the bound is in effect a minimum rate: one chunk per
   --transfer-idle seconds, about 550 bytes/s at 30 s. *)

let transfer_dir ctx = Filename.concat ctx.state_dir "transfer"

(* The sandboxes with an export or import under way: one at a time. *)
let under_way : (Spec.Name.t, unit) Hashtbl.t = Hashtbl.create 4

(* A download's chunk: small, so that --transfer-idle's minimum rate is far
   below any real link's. *)
let export_chunk = 16384
let transfer_file ctx kind = Filename.concat (transfer_dir ctx) (Printf.sprintf "%s-%s" kind (random_hex 8))

(* For [timeout] in the container: the whole seconds left, at least 1. *)
let seconds_left ctx ~deadline = string_of_int (max 1 (int_of_float (Float.ceil (deadline -. Eio.Time.now ctx.clock))))

(* A command in the sandbox, as its user, in the workspace, by [deadline]. *)
let in_sandbox_by ctx ~deadline ?stdin (name : Spec.Name.t) args =
  by ctx ~deadline (fun () ->
      Result.map_error
        (fun e -> `Failed e)
        (podman ctx ?stdin
           ([ "exec"; "-i"; "--user"; "agent"; "--workdir"; workspace; (name :> string); "timeout"; "-s"; "KILL"; seconds_left ctx ~deadline ]
           @ args)))

(* git in the sandbox, by [deadline]. core.fsmonitor off: a first defence
   against the agent's repository running a command of its own, not the
   fix (a clean filter is another way in, which the deadline bounds). *)
let git_by ctx ~deadline ?stdin name args = in_sandbox_by ctx ~deadline ?stdin name ("git" :: "-c" :: "core.fsmonitor=false" :: args)

(* A transfer's file in the sandbox, removed with its own short bound,
   also when the request is being cancelled (a client gone): protected, so
   that the cancellation does not leave it behind. *)
let remove_in_sandbox ctx name path =
  Eio.Cancel.protect (fun () ->
      ignore (in_sandbox_by ctx ~deadline:(Eio.Time.now ctx.clock +. 10.0) name [ "rm"; "-f"; path ]))

(* The sandbox's file [src] into control's new file [dst] (0600), by
   [deadline], at most [limit] bytes, counted here as they arrive: the
   sandbox cannot make it more. *)
let copy_out ctx ~deadline ~limit (name : Spec.Name.t) src dst =
  by ctx ~deadline (fun () ->
      Eio.Switch.run @@ fun sw ->
      let r, w = Eio.Process.pipe ~sw ctx.mgr in
      let p =
        Eio.Process.spawn ~sw ctx.mgr ~stdout:w
          [ "podman"; "exec"; "--user"; "agent"; (name :> string); "timeout"; "-s"; "KILL"; seconds_left ctx ~deadline; "cat"; src ]
      in
      Eio.Flow.close w;
      match Unix.openfile dst [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL; Unix.O_CLOEXEC ] 0o600 with
      | exception (Unix.Unix_error _ as e) -> Error (`Failed (Files.message e))
      | fd -> (
          Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
          let buf = Cstruct.create 65536 in
          let rec loop total =
            match Eio.Flow.single_read r buf with
            | n when total + n > limit -> Error `Too_large
            | n ->
                Files.write_all fd (Cstruct.to_string ~len:n buf) 0;
                loop (total + n)
            | exception End_of_file -> (
                match Eio.Process.await p with
                | `Exited 0 -> Ok ()
                | `Exited c -> Error (`Failed (Printf.sprintf "copying the bundle out: exit %d" c))
                | `Signaled n -> Error (`Failed (Printf.sprintf "copying the bundle out: signal %d" n)))
          in
          try loop 0 with Unix.Unix_error _ as e -> Error (`Failed (Files.message e))))

(* Control's file [src] into the sandbox's new file [dst], by [deadline]. *)
let copy_in ctx ~deadline (name : Spec.Name.t) src dst =
  by ctx ~deadline (fun () ->
      Eio.Path.with_open_in Eio.Path.(ctx.fs / src) @@ fun source ->
      Eio.Switch.run @@ fun sw ->
      let err = Buffer.create 256 in
      let p =
        Eio.Process.spawn ~sw ctx.mgr ~stdin:source ~stderr:(Eio.Flow.buffer_sink err)
          [
            "podman"; "exec"; "-i"; "--user"; "agent"; (name :> string); "timeout"; "-s"; "KILL"; seconds_left ctx ~deadline;
            "sh"; "-c"; "cat > " ^ Filename.quote dst;
          ]
      in
      match Eio.Process.await p with
      | `Exited 0 -> Ok ()
      | _ -> Error (`Failed ("copying the bundle in: " ^ String.trim (Buffer.contents err))))

(* A client's upload into control's new file [dst] (0600), at most [limit]
   bytes; an hour at most, and never --transfer-idle seconds without a
   byte. Outside any lock. *)
let receive ctx ~limit body dst =
  match Unix.openfile dst [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL; Unix.O_CLOEXEC ] 0o600 with
  | exception (Unix.Unix_error _ as e) -> Error (`Failed (Files.message e))
  | fd -> (
      Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
      let buf = Cstruct.create 65536 in
      let rec loop total =
        match Eio.Time.with_timeout ctx.clock ctx.transfer_idle (fun () -> Ok (Eio.Flow.single_read body buf)) with
        | Error `Timeout -> Error `Upload_stalled
        | Ok n when total + n > limit -> Error `Too_large
        | Ok n ->
            Files.write_all fd (Cstruct.to_string ~len:n buf) 0;
            loop (total + n)
        | exception End_of_file -> Ok ()
      in
      match Eio.Time.with_timeout_exn ctx.clock 3600.0 (fun () -> loop 0) with
      | r -> r
      | exception Eio.Time.Timeout -> Error `Upload_timeout
      | exception ((Eio.Io _ | Unix.Unix_error _) as e) -> Error (`Failed (Printexc.to_string e)))

(* A transfer's failure, for the client: a status, a reason, a message, and
   the record for a 409. *)
type transfer_error = { status : Http.Status.t; reason : string option; message : string; sandbox : sandbox option }

let fail_transfer ?reason ?sandbox status message = Error { status; reason; message; sandbox }

(* The answer to a failed transfer, for every route: the error, its reason
   and the sandbox's record when there is one. *)
let respond_transfer_error e =
  respond_json ~status:e.status
    (`Assoc
      ([ ("error", `String e.message) ]
      @ (match e.reason with Some r -> [ ("reason", `String r) ] | None -> [])
      @ match e.sandbox with Some s -> [ ("sandbox", sandbox_json s) ] | None -> []))

let sandbox_timeout ctx =
  fail_transfer ~reason:"sandbox_timeout" `Gateway_timeout
    (Printf.sprintf "the sandbox's commands did not finish within %g s" ctx.transfer_deadline)

(* Export's half in the sandbox, under its lock and by one deadline: the
   sandbox is the one the request found (its container), still running;
   the turn check; commitDirty's commit; the bundle; its copy out to
   [local], bounded. The bundle in the sandbox is removed, under the lock,
   with its own short bound. *)
let export_in_sandbox ctx ~s0 ~r ~base ~commit_dirty ~message ~force ~local =
  let deadline = Eio.Time.now ctx.clock +. ctx.transfer_deadline in
  let name = s0.name in
  let ( let* ) = Result.bind in
  let git ?stdin args = git_by ctx ~deadline ?stdin name args in
  let failed = function
    | `Timeout -> sandbox_timeout ctx
    | `Failed e -> fail_transfer ~reason:"git" `Internal_server_error e
  in
  match find_sandbox ctx name with
  | Error e -> fail_transfer `Internal_server_error e
  | Ok None -> fail_transfer `Not_found ("no sandbox " ^ (name :> string))
  (* Made again for the same key meanwhile: not the sandbox asked for. *)
  | Ok (Some s) when s.container_id <> s0.container_id -> fail_transfer `Not_found ("no sandbox " ^ (name :> string))
  | Ok (Some s) when s.state <> Running ->
      fail_transfer ~reason:"not_running" ~sandbox:s `Conflict ("the sandbox is " ^ state_text s.state)
  | Ok (Some s) -> (
      (* With force, agentd is not asked: neither a turn that never ends
         nor an agentd that cannot answer (the 502) keeps the work in. *)
      let busy =
        if force || s.mode <> Relay then Ok false
        else by ctx ~deadline (fun () -> Result.map_error (fun e -> `Agentd e) (turn_in_progress ctx name))
      in
      match busy with
      | Error `Timeout -> sandbox_timeout ctx
      | Error (`Agentd e) -> fail_transfer `Bad_gateway e
      | Ok true ->
          fail_transfer ~reason:"turn_in_progress" ~sandbox:s `Conflict "a turn is in progress (force=1 to export anyway)"
      | Ok false -> (
          let committed =
            match commit_dirty with
            | None | Some No_commit -> Ok ()
            | Some ((Tracked | All) as mode) -> (
                let* head =
                  match git [ "symbolic-ref"; "--quiet"; "--short"; "HEAD" ] with
                  | Ok h -> Ok (String.trim h)
                  | Error `Timeout -> sandbox_timeout ctx
                  | Error (`Failed _) -> fail_transfer ~reason:"not_on_ref" ~sandbox:s `Conflict "HEAD is not on a branch"
                in
                if head <> r then
                  fail_transfer ~reason:"not_on_ref" ~sandbox:s `Conflict (Printf.sprintf "HEAD is on %s, not %s" head r)
                else
                  let* () =
                    match git [ "add"; (if mode = Tracked then "-u" else "-A") ] with Ok _ -> Ok () | Error e -> failed e
                  in
                  match git [ "diff"; "--cached"; "--quiet" ] with
                  | Ok _ -> Ok () (* nothing staged *)
                  | Error `Timeout -> sandbox_timeout ctx
                  | Error (`Failed _) -> (
                      match
                        git ~stdin:message
                          [ "-c"; "core.hooksPath=/dev/null"; "-c"; "commit.gpgsign=false"; "commit"; "--no-verify"; "--file=-" ]
                      with
                      | Ok _ -> Ok ()
                      | Error e -> failed e))
          in
          let* () = committed in
          let bundle = Printf.sprintf "/tmp/abscind-export-%s.bundle" (random_hex 8) in
          (* The bundle in the sandbox: this function's, removed here. *)
          Fun.protect ~finally:(fun () -> remove_in_sandbox ctx name bundle) @@ fun () ->
          let range = match base with Some b -> b ^ ".." ^ r | None -> r in
          let* () =
            match git [ "bundle"; "create"; bundle; range ] with
            | Ok _ -> Ok ()
            | Error `Timeout -> sandbox_timeout ctx
            | Error (`Failed e) when contains e "empty bundle" ->
                fail_transfer ~reason:"nothing_to_export" ~sandbox:s `Conflict ("nothing to export: " ^ range)
            | Error (`Failed e) -> fail_transfer ~reason:"git" `Bad_request ("git bundle: " ^ e)
          in
          match copy_out ctx ~deadline ~limit:ctx.max_export name bundle local with
          | Ok () -> Ok ()
          | Error `Timeout -> sandbox_timeout ctx
          | Error `Too_large ->
              fail_transfer ~reason:"too_large" `Request_entity_too_large
                (Printf.sprintf "the bundle is larger than %d bytes" ctx.max_export)
          | Error (`Failed e) -> fail_transfer ~reason:"git" `Internal_server_error e))

let export_route (ctx : _ ctx) ~conn_sw uri (name : Spec.Name.t) =
  let ref_ = Uri.get_query_param uri "ref" and base = Uri.get_query_param uri "base" in
  let commit_dirty =
    match Uri.get_query_param uri "commitDirty" with
    | None | Some ("0" | "false") -> Some No_commit
    | Some "tracked" -> Some Tracked
    | Some ("all" | "1" | "true") -> Some All
    | Some _ -> None
  in
  let message = Option.value (Uri.get_query_param uri "message") ~default:"Work in progress" in
  let force = query_flag uri "force" in
  (* Each 409 says why, for the client to react: retry later, switch
     branch, or report that there is nothing new. *)
  let conflict ~reason message sandbox =
    respond_json ~status:`Conflict
      (`Assoc
        [
          ("error", `String message);
          ("reason", `String reason);
          ("sandbox", match sandbox with Some s -> sandbox_json s | None -> `Null);
        ])
  in
  match (ref_, base) with
  | _ when commit_dirty = None -> respond_error `Bad_request "commitDirty: tracked or all"
  | None, _ -> respond_error `Bad_request "ref is required"
  | Some r, _ when not (valid_git_name r) -> respond_error `Bad_request "invalid ref"
  | _, Some b when not (valid_git_name b) -> respond_error `Bad_request "invalid base"
  (* Any text, several lines included (git reads it on stdin), but no NUL. *)
  | _ when String.contains message '\000' || String.length message > 16384 ->
      respond_error `Bad_request "invalid message"
  | Some r, base -> (
      match find_sandbox ctx name with
      | Error e -> respond_error `Internal_server_error e
      | Ok None -> respond_error `Not_found ("no sandbox " ^ (name :> string))
      | Ok (Some s) when s.state <> Running ->
          conflict ~reason:"not_running" ("the sandbox is " ^ state_text s.state) (Some s)
      | Ok (Some s) when Hashtbl.mem under_way name ->
          conflict ~reason:"transfer_in_progress" "an export or import of this sandbox is under way" (Some s)
      | Ok (Some s0) -> (
          (* The transfer: its slot and control's copy of the bundle. Its
             owner is the response, which releases it when it ends; or this
             function, when there is nothing to stream; or, if the response
             never starts, the client connection's end. Once only. *)
          Hashtbl.replace under_way name ();
          let local = transfer_file ctx "export" in
          let released = ref false and hook = ref Eio.Switch.null_hook in
          let release () =
            if not !released then (
              released := true;
              Eio.Switch.remove_hook !hook;
              (try Sys.remove local with Sys_error _ -> ());
              Hashtbl.remove under_way name)
          in
          hook := Eio.Switch.on_release_cancellable conn_sw release;
          let made =
            match with_lock ctx name (fun () -> export_in_sandbox ctx ~s0 ~r ~base ~commit_dirty ~message ~force ~local) with
            | made -> made
            | exception e ->
                release ();
                raise e
          in
          match made with
          | Error e ->
              release ();
              respond_transfer_error e
          | Ok () ->
              (* From control's copy: the sandbox is not touched again. *)
              `Expert
                ( streaming_response "application/x-git-bundle",
                  fun _ic oc ->
                    Fun.protect ~finally:release @@ fun () ->
                    let fd = Unix.openfile local [ Unix.O_RDONLY; Unix.O_CLOEXEC ] 0 in
                    Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
                    let oc = Flush_deadline.create oc in
                    let send text =
                      Flush_deadline.string oc text;
                      Flush_deadline.flush ~clock:ctx.clock ~idle:ctx.transfer_idle oc
                    in
                    let buf = Bytes.create export_chunk in
                    let rec copy () =
                      match Unix.read fd buf 0 export_chunk with
                      | 0 -> send "0\r\n\r\n"
                      | n ->
                          send (Printf.sprintf "%x\r\n%s\r\n" n (Bytes.sub_string buf 0 n));
                          copy ()
                    in
                    (* A client gone or stalled: the connection is dropped,
                       with no terminal chunk, so that a cut bundle is not
                       a complete response; the slot is freed. *)
                    try copy () with
                    | Flush_deadline.Stalled ->
                        Logs.info (fun m ->
                            m "%s: an export's client took no chunk for %g s: dropped" (name :> string) ctx.transfer_idle);
                        raise Websocket.Connection_done
                    | Eio.Io _ -> raise Websocket.Connection_done )))

(* --- Import (A3) ---------------------------------------------------------------

   PUT /v1/sandboxes/ID/import?branch=B[&start=S], a git bundle in the body
   (made by the client from its own mirror, with its own credential): code
   in, at any time. It only updates upstream refs (refs/remotes/upstream/*,
   from the bundle's branches), never the working tree or the agent's
   branches, so it is idempotent and safe on kept volumes. Only the first
   import into an empty workspace creates the repository and checks out S
   (default B) from upstream/B. *)

(* Import's half in the sandbox, under its lock and by one deadline: the
   sandbox is the one the request found (its container), still running;
   the bundle copied in from [local]; steps 2 to 4. The bundle in the
   sandbox is removed, under the lock, with its own short bound. *)
let import_in_sandbox ctx ~s0 ~branch:b ~start ~local =
  let deadline = Eio.Time.now ctx.clock +. ctx.transfer_deadline in
  let name = s0.name in
  let ( let* ) = Result.bind in
  let git args = git_by ctx ~deadline name args in
  match find_sandbox ctx name with
  | Error e -> fail_transfer `Internal_server_error e
  | Ok None -> fail_transfer `Not_found ("no sandbox " ^ (name :> string))
  | Ok (Some s) when s.container_id <> s0.container_id -> fail_transfer `Not_found ("no sandbox " ^ (name :> string))
  | Ok (Some s) when s.state <> Running -> fail_transfer ~reason:"not_running" `Conflict ("the sandbox is " ^ state_text s.state)
  | Ok (Some _) ->
      let bundle = Printf.sprintf "/tmp/abscind-import-%s.bundle" (random_hex 8) in
      (* The bundle in the sandbox: this function's, removed here. *)
      Fun.protect ~finally:(fun () -> remove_in_sandbox ctx name bundle) @@ fun () ->
      let* () =
        match copy_in ctx ~deadline name local bundle with
        | Ok () -> Ok ()
        | Error `Timeout -> sandbox_timeout ctx
        | Error (`Failed e) -> fail_transfer ~reason:"receive" `Internal_server_error e
      in
      let* has_repo, fresh =
        match (git [ "rev-parse"; "--git-dir" ], git [ "rev-parse"; "--verify"; "--quiet"; "HEAD" ]) with
        | Error `Timeout, _ | _, Error `Timeout -> sandbox_timeout ctx
        | repo, head -> Ok (Result.is_ok repo, Result.is_error head)
      in
      (* 2. The repository, if there is none yet, only in an empty
         workspace. "First import" means nothing checked out yet, so that a
         first import that failed halfway can be retried. *)
      let* () =
        if not fresh then Ok ()
        else
          match in_sandbox_by ctx ~deadline name [ "sh"; "-c"; "[ -z \"$(ls -A | grep -v '^\\.git$')\" ]" ] with
          | Error `Timeout -> sandbox_timeout ctx
          | Error (`Failed _) ->
              fail_transfer ~reason:"workspace_not_empty" `Conflict "the workspace has files but nothing checked out"
          | Ok _ when has_repo -> Ok ()
          | Ok _ -> (
              match git [ "init"; "--quiet"; "--initial-branch"; start ] with
              | Ok _ -> Ok ()
              | Error `Timeout -> sandbox_timeout ctx
              | Error (`Failed e) -> fail_transfer ~reason:"git" `Internal_server_error ("git init: " ^ e))
      in
      (* 3. The bundle's branches, as upstream refs only. *)
      let* () =
        match git [ "bundle"; "verify"; "--quiet"; bundle ] with
        | Error `Timeout -> sandbox_timeout ctx
        | Error (`Failed e) -> fail_transfer ~reason:"bad_bundle" `Bad_request ("git bundle verify: " ^ String.trim e)
        | Ok _ -> (
            match git [ "fetch"; "--quiet"; "--no-tags"; bundle; "+refs/heads/*:refs/remotes/upstream/*" ] with
            | Ok _ -> Ok ()
            | Error `Timeout -> sandbox_timeout ctx
            | Error (`Failed e) -> fail_transfer ~reason:"bad_bundle" `Bad_request ("git fetch: " ^ String.trim e))
      in
      (* 4. The first import starts a branch. *)
      let* () =
        if not fresh then Ok ()
        else
          match git [ "rev-parse"; "--verify"; "--quiet"; "refs/remotes/upstream/" ^ b ] with
          | Error `Timeout -> sandbox_timeout ctx
          | Error (`Failed _) -> fail_transfer ~reason:"no_such_branch" `Bad_request ("the bundle has no branch " ^ b)
          | Ok _ -> (
              match git [ "checkout"; "--quiet"; "-B"; start; "refs/remotes/upstream/" ^ b ] with
              | Ok _ -> Ok ()
              | Error `Timeout -> sandbox_timeout ctx
              | Error (`Failed e) -> fail_transfer ~reason:"git" `Internal_server_error ("git checkout: " ^ e))
      in
      let refs =
        match git [ "for-each-ref"; "--format=%(refname:lstrip=3) %(objectname)"; "refs/remotes/upstream/" ] with
        | Ok out ->
            String.split_on_char '\n' out
            |> List.filter_map (fun l ->
                   match String.split_on_char ' ' (String.trim l) with [ r; sha ] -> Some (r, `String sha) | _ -> None)
        | Error _ -> []
      in
      let head =
        match git [ "symbolic-ref"; "--quiet"; "--short"; "HEAD" ] with Ok h -> `String (String.trim h) | Error _ -> `Null
      in
      Ok (`Assoc [ ("created", `Bool fresh); ("head", head); ("upstream", `Assoc refs) ])

let import_route (ctx : _ ctx) uri (name : Spec.Name.t) body =
  let branch = Uri.get_query_param uri "branch" and start = Uri.get_query_param uri "start" in
  let conflict ~reason message =
    respond_json ~status:`Conflict (`Assoc [ ("error", `String message); ("reason", `String reason) ])
  in
  match (branch, start) with
  | None, _ -> respond_error `Bad_request "branch is required"
  | Some b, _ when not (valid_git_name b) -> respond_error `Bad_request "invalid branch"
  | _, Some s when not (valid_git_name s) -> respond_error `Bad_request "invalid start"
  | Some b, start -> (
      let start = Option.value start ~default:b in
      match find_sandbox ctx name with
      | Error e -> respond_error `Internal_server_error e
      | Ok None -> respond_error `Not_found ("no sandbox " ^ (name :> string))
      | Ok (Some s) when s.state <> Running -> conflict ~reason:"not_running" ("the sandbox is " ^ state_text s.state)
      | Ok (Some _) when Hashtbl.mem under_way name ->
          conflict ~reason:"transfer_in_progress" "an export or import of this sandbox is under way"
      | Ok (Some s0) -> (
          (* The transfer: its slot and control's copy of the upload, this
             function's, released by its [finally] on every path. *)
          Hashtbl.replace under_way name ();
          let local = transfer_file ctx "import" in
          Fun.protect
            ~finally:(fun () ->
              (try Sys.remove local with Sys_error _ -> ());
              Hashtbl.remove under_way name)
          @@ fun () ->
          let answer = function Ok json -> respond_json json | Error e -> respond_transfer_error e in
          (* An upload cut short, its body unread: once answered, the
             connection is dropped, or cohttp would read the rest of the
             body as the next request. The answer is written after this
             function's [finally] (cohttp writes it once the route has
             returned), so the slot is free first; to a client not
             reading it may not be taken, so it is bounded too. *)
          let and_drop (`Response write) =
            `Response
              (fun arg ->
                ignore (Eio.Time.with_timeout ctx.clock ctx.transfer_idle (fun () -> Ok (write arg)));
                raise Websocket.Connection_done)
          in
          (* 1. The upload, on control's side, without the lock. *)
          match receive ctx ~limit:ctx.max_import body local with
          | Error `Too_large ->
              answer
                (fail_transfer ~reason:"too_large" `Request_entity_too_large
                   (Printf.sprintf "the bundle is larger than %d bytes" ctx.max_import))
          | Error `Upload_stalled ->
              Logs.info (fun m -> m "%s: an import's client sent nothing for %g s: dropped" (name :> string) ctx.transfer_idle);
              and_drop
                (answer
                   (fail_transfer ~reason:"receive" `Request_timeout
                      (Printf.sprintf "the upload sent nothing for %g s" ctx.transfer_idle)))
          | Error `Upload_timeout ->
              and_drop (answer (fail_transfer ~reason:"receive" `Request_timeout "the upload took over an hour"))
          | Error (`Failed e) -> answer (fail_transfer ~reason:"receive" `Internal_server_error e)
          | Ok () -> answer (with_lock ctx name (fun () -> import_in_sandbox ctx ~s0 ~branch:b ~start ~local))))

(* DELETE /v1/sandboxes/ID/upstream?branch=X (repeatable): forget upstream
   refs, e.g. merged branches; imports never delete any. *)
let prune_route (ctx : _ ctx) uri (name : Spec.Name.t) =
  let branches = List.concat_map (fun (k, vs) -> if k = "branch" then vs else []) (Uri.query uri) in
  match branches with
  | [] -> respond_error `Bad_request "branch is required (repeatable)"
  | _ when not (List.for_all valid_git_name branches) -> respond_error `Bad_request "invalid branch"
  | _ -> (
      (* Under the lock, as it writes refs an import may be fetching, and by
         the transfers' deadline: the repository is the agent's, and a hook
         (reference-transaction) may never return. *)
      with_lock ctx name @@ fun () ->
      match find_sandbox ctx name with
      | Error e -> respond_error `Internal_server_error e
      | Ok None -> respond_error `Not_found ("no sandbox " ^ (name :> string))
      | Ok (Some s) when s.state <> Running ->
          respond_json ~status:`Conflict
            (`Assoc [ ("error", `String ("the sandbox is " ^ state_text s.state)); ("reason", `String "not_running") ])
      | Ok (Some _) -> (
          let deadline = Eio.Time.now ctx.clock +. ctx.transfer_deadline in
          (* Deleting a ref that is not there is fine. *)
          let timed_out =
            List.exists
              (fun b -> git_by ctx ~deadline name [ "update-ref"; "-d"; "refs/remotes/upstream/" ^ b ] = Error `Timeout)
              branches
          in
          match (timed_out, sandbox_timeout ctx) with true, Error e -> respond_transfer_error e | _ -> no_content ()))

(* At most this many untracked paths in GET …/git. *)
let max_untracked = 200

(* A path as JSON text: git's bytes when they are UTF-8, else with each
   invalid byte replaced by U+FFFD. *)
let utf_8_or_replaced s =
  if String.is_valid_utf_8 s then s
  else
    let b = Buffer.create (String.length s) in
    let rec go i =
      if i < String.length s then (
        let d = String.get_utf_8_uchar s i in
        Buffer.add_utf_8_uchar b (if Uchar.utf_decode_is_valid d then Uchar.utf_decode_uchar d else Uchar.rep);
        go (i + Uchar.utf_decode_length d))
    in
    go 0;
    Buffer.contents b

(* GET /v1/sandboxes/ID/git: the repository's state, for the client (before
   an export) and for showing a workstream: [dirty], [modified] (tracked
   files changed, staged or not), [untracked] (files neither tracked nor
   ignored, which [commitDirty=tracked] leaves out; at most
   {!max_untracked}, [untrackedTruncated] beyond). *)
let git_route (ctx : _ ctx) (name : Spec.Name.t) =
  match find_sandbox ctx name with
  | Error e -> respond_error `Internal_server_error e
  | Ok None -> respond_error `Not_found ("no sandbox " ^ (name :> string))
  | Ok (Some s) when s.state <> Running ->
      respond_json ~status:`Conflict
        (`Assoc [ ("error", `String ("the sandbox is " ^ state_text s.state)); ("reason", `String "not_running") ])
  | Ok (Some _) -> (
      match sandbox_git ctx name [ "rev-parse"; "--git-dir" ] with
      | Error _ -> respond_json (`Assoc [ ("repository", `Bool false) ])
      | Ok _ ->
          let refs prefix =
            match sandbox_git ctx name [ "for-each-ref"; "--format=%(refname) %(objectname)"; prefix ] with
            | Ok out ->
                String.split_on_char '\n' out
                |> List.filter_map (fun l ->
                       match String.split_on_char ' ' (String.trim l) with
                       | [ r; sha ] when String.starts_with ~prefix r ->
                           Some (String.sub r (String.length prefix) (String.length r - String.length prefix), `String sha)
                       | _ -> None)
            | Error _ -> []
          in
          let head =
            match sandbox_git ctx name [ "symbolic-ref"; "--quiet"; "--short"; "HEAD" ] with
            | Ok h -> `String (String.trim h)
            | Error _ -> `Null
          in
          (* Porcelain v2, NUL-separated: "1 "/"2 "/"u " entries are tracked
             files' changes (a "2 " one is followed by its original path),
             "? " ones untracked files, each listed (not their directory);
             ignored files are not listed. *)
          let status =
            match sandbox_git ctx name [ "status"; "--porcelain=v2"; "-z"; "--untracked-files=all" ] with
            | Ok out ->
                let rec go m u = function
                  | [] -> Some (m, List.rev u)
                  | e :: rest when String.starts_with ~prefix:"2 " e ->
                      go (m + 1) u (match rest with _ :: r -> r | [] -> [])
                  | e :: rest when String.starts_with ~prefix:"1 " e || String.starts_with ~prefix:"u " e ->
                      go (m + 1) u rest
                  | e :: rest when String.starts_with ~prefix:"? " e ->
                      (* One past the cap is enough to say it was reached. *)
                      let u = if List.compare_length_with u max_untracked > 0 then u else String.sub e 2 (String.length e - 2) :: u in
                      go m u rest
                  | _ :: rest -> go m u rest
                in
                go 0 [] (List.filter (( <> ) "") (String.split_on_char '\000' out))
            | Error _ -> None
          in
          let dirty, modified_json, untracked_json, truncated =
            match status with
            | Some (m, u) ->
                let shown = List.filteri (fun i _ -> i < max_untracked) u in
                ( `Bool (m > 0 || u <> []),
                  `Int m,
                  `List (List.map (fun p -> `String (utf_8_or_replaced p)) shown),
                  `Bool (List.compare_length_with u max_untracked > 0) )
            | None -> (`Null, `Null, `Null, `Null)
          in
          respond_json
            (`Assoc
              [
                ("repository", `Bool true);
                ("head", head);
                ("dirty", dirty);
                ("modified", modified_json);
                ("untracked", untracked_json);
                ("untrackedTruncated", truncated);
                ("branches", `Assoc (refs "refs/heads/"));
                ("upstream", `Assoc (refs "refs/remotes/upstream/"));
              ]))
