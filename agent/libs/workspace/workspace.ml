(** Text file access and terminal execution for ACP's [fs/*] and [terminal/*]
    methods, relative to a workspace root.

    Paths are checked in two steps: [relative] rejects paths that lexically
    leave the root, then every access goes through an Eio directory handle
    opened on the root, which refuses to follow [..] or symlinks out of it.
    This catches agent mistakes; it is not a security boundary (terminal
    commands are unrestricted), the container is. *)

type exit_status = Acp.exit_status = Exited of int | Signaled of int | Unknown

type error =
  | Outside_workspace of string
  | Not_found of string
  | Not_a_directory of string
  | Is_a_directory of string
  | Permission_denied of string
  | Too_large of string
  | Io_error of { path : string; message : string }
  | Command_not_found of string
  | Spawn_failed of { command : string; message : string }
  | Unknown_terminal of string
  | Terminal_failed of { id : string; message : string }

(* The most a read answers (hzw42jb4). Its content goes to the agent as a
   string in one JSON-RPC line, which must stay within what an adapter
   reads: 8 MiB for ours (mock_adapter, claude_adapter); Vibe's ACP
   library reads up to 50 MiB. So the bound is on the content as JSON
   encodes it ([json_length]), up to 6 times its bytes, keeping 64 KiB of
   the line for the rest of the answer (the envelope and the adapter's
   request id). *)
let read_limit = (8 * 1024 * 1024) - (64 * 1024)

(* The length of [s] as a JSON string, quotes excluded, as Yojson writes
   it (agentd's lines are Yojson.Safe.to_string). *)
let json_length s =
  let n = ref 0 in
  String.iter
    (fun c ->
      n :=
        !n
        +
        match c with
        | '"' | '\\' | '\b' | '\012' | '\n' | '\r' | '\t' -> 2
        | '\000' .. '\031' | '\127' -> 6
        | _ -> 1)
    s;
  !n

let error_message = function
  | Outside_workspace path -> path ^ ": path leads outside the workspace"
  | Not_found path -> path ^ ": no such file or directory"
  | Not_a_directory path -> path ^ ": not a directory"
  | Is_a_directory path -> path ^ ": is a directory"
  | Permission_denied path ->
      path ^ ": permission denied (or a symlink leads out of the workspace)"
  | Too_large path ->
      Printf.sprintf "%s: over %d MiB; read it in parts, with line and limit" path (read_limit / 1024 / 1024)
  | Io_error { path; message } -> path ^ ": " ^ message
  | Command_not_found command -> command ^ ": command not found"
  | Spawn_failed { command; message } -> command ^ ": " ^ message
  | Unknown_terminal id -> "unknown terminal: " ^ id
  | Terminal_failed { id; message } -> "terminal " ^ id ^ ": its exit could not be awaited: " ^ message

type terminal = {
  id : string;
  buffer : Buffer.t;
  limit : int;
  mutable truncated : bool;
  mutable incomplete : (string * string) list;
      (** Streams whose reading failed, each with why, in order: what
          followed is missing (rg8pgbe3). *)
  mutable exit : (exit_status, string) result option;
      (** [Error]: its exit could not be awaited (why). *)
  mutable waiters : (exit_status, error) result Eio.Promise.u list;
  mutable kill_proc : unit -> unit;
  mutable released : bool;
}

(* Who the agent's processes run as, when not as us (agentd --agent-user). *)
type run_as = { uid : int; gid : int; user : string; home : string }

let run_as_of_name name =
  match Unix.getpwnam name with
  | pw -> Ok { uid = pw.Unix.pw_uid; gid = pw.Unix.pw_gid; user = name; home = pw.Unix.pw_dir }
  | exception Not_found -> Error ("no such user: " ^ name)

let run_as_env r = [ ("HOME", r.home); ("USER", r.user); ("LOGNAME", r.user) ]

(* See workspace.mli. The order matters: groups and gid while we may still
   set them, the uid last. *)
let become r =
  Unix.setgroups [||];
  Unix.setgid r.gid;
  Unix.setuid r.uid

(* The environment, with [overrides] replacing inherited entries (with
   duplicates, getenv returns the first match and an override would be
   lost); and HOME, USER and LOGNAME set for [run_as]. *)
let environment ?run_as overrides =
  let overrides = overrides @ match run_as with Some r -> run_as_env r | None -> [] in
  let overridden entry =
    match String.index_opt entry '=' with
    | Some i -> List.mem_assoc (String.sub entry 0 i) overrides
    | None -> false
  in
  let base = Unix.environment () |> Array.to_list |> List.filter (fun e -> not (overridden e)) in
  Array.of_list (base @ List.map (fun (k, v) -> k ^ "=" ^ v) overrides)

let find_executable command =
  if String.contains command '/' then Some command
  else
    String.split_on_char ':' (Option.value (Sys.getenv_opt "PATH") ~default:"/usr/bin:/bin")
    |> List.find_map (fun dir ->
           let path = Filename.concat dir command in
           if Sys.file_exists path && not (Sys.is_directory path) then Some path else None)

let fd_of flow =
  match Eio_unix.Resource.fd_opt flow with
  | Some fd -> fd
  | None -> invalid_arg "spawn: not a file descriptor"

(* Starts [args], as [run_as] if given (setgid, setuid, its HOME). The
   standard streams must be backed by file descriptors (pipes, files). *)
let spawn ~sw mgr ?run_as ?pgid ?cwd ?(env = []) ~stdin ~stdout ~stderr args =
  match (run_as, pgid) with
  | None, None ->
      (Eio.Process.spawn ~sw mgr ?cwd ~stdin ~stdout ~stderr ~env:(environment env) args
        :> Eio_unix.Process.ty Eio.Resource.t)
  | _ -> (
      match args with
      | [] -> invalid_arg "spawn: no command"
      | command :: _ -> (
          match find_executable command with
          | None -> raise (Eio.Fs.err (Eio.Fs.Not_found (Eio_unix.Unix_error (Unix.ENOENT, "execve", command))))
          | Some executable ->
              (* What [become] sets: Eio sets the gid and uid only, so the
                 groups must already be none here (agentd drops its own at
                 start), or another user would get them. Becoming our own
                 user and group hands over nothing (tests on the host). *)
              let changes_user =
                match run_as with Some r -> r.uid <> Unix.getuid () || r.gid <> Unix.getgid () | None -> false
              in
              if changes_user && Unix.getgroups () <> [||] then
                invalid_arg "spawn ~run_as: this process has supplementary groups, which the user would keep";
              let uid = Option.map (fun r -> r.uid) run_as in
              let gid = Option.map (fun r -> r.gid) run_as in
              Eio_unix.Process.spawn_unix ~sw mgr ?cwd ?pgid ?uid ?gid ~env:(environment ?run_as env)
                ~executable
                ~fds:[ (0, fd_of stdin, `Blocking); (1, fd_of stdout, `Blocking); (2, fd_of stderr, `Blocking) ]
                args))

type signalled = [ `Sent | `Not_permitted | `Failed ]

type agent = {
  run_as : run_as;
  signal : int -> int -> signalled;
  enter_cgroup : string option;
}

type t = {
  root : string;  (* Canonical absolute path of the root. *)
  dir : Eio.Fs.dir_ty Eio.Path.t;
      (* The root opened as a directory. Paths below it cannot escape it. *)
  sw : Eio.Switch.t;  (* Owns terminal processes and their readers. *)
  mgr : Eio_unix.Process.mgr_ty Eio.Resource.t;
  run_as : run_as option;  (* Terminals run as this user, if given. *)
  signal : (int -> int -> signalled) option;
      (* With [run_as]: how to signal a terminal (pid, signal), which we
         cannot do ourselves (gsjee8gp). *)
  enter_cgroup : string option;
      (* With [run_as]: agentd's executable, whose [enter-cgroup --existing]
         starts a terminal given a cgroup (ynjf6zhy). *)
  fs_helper : string list option;
      (* fs/* go through this command (as [run_as]), never with our own
         rights in the agent's tree. *)
  terminals : (string, terminal) Hashtbl.t;
  mutable next_terminal : int;
  output_limit : int;  (* Default output bytes kept per terminal. *)
  await : Eio_unix.Process.ty Eio.Resource.t -> Eio.Process.exit_status;
  read : Eio.Flow.source_ty Eio.Resource.t -> Cstruct.t -> int;
      (* Eio's, but for tests (For_tests): the two calls whose failures
         no real process provokes. *)
}

let create_with ~await ~read ?agent ?fs_helper ~sw ~fs ~mgr ~root ~output_limit () =
  let run_as, signal, enter_cgroup =
    match agent with Some (a : agent) -> (Some a.run_as, Some a.signal, a.enter_cgroup) | None -> (None, None, None)
  in
  let root = Unix.realpath root in
  {
    await;
    read;
    root;
    dir = (Eio.Path.open_dir ~sw Eio.Path.(fs / root) :> Eio.Fs.dir_ty Eio.Path.t);
    sw;
    mgr = (mgr :> Eio_unix.Process.mgr_ty Eio.Resource.t);
    run_as;
    signal;
    enter_cgroup;
    fs_helper;
    terminals = Hashtbl.create 4;
    next_terminal = 1;
    output_limit;
  }

(* How long [close_all] waits for the terminals it killed. *)
let close_all_wait = 5.0

let create ?agent ?fs_helper ~sw ~fs ~mgr ~root ~output_limit () =
  create_with ~await:Eio.Process.await ~read:Eio.Flow.single_read ?agent ?fs_helper ~sw ~fs ~mgr ~root ~output_limit
    ()

module For_tests = struct
  let create = create_with
end

let root t = t.root

let segments path =
  String.split_on_char '/' path |> List.filter (fun s -> s <> "" && s <> ".")

(* [relative t path] is [path] as segments below the root, with ".." resolved
   lexically. Absolute paths must start with the root. This only looks at the
   string: symlinks are left to the Eio directory handle. *)
let relative t path =
  let escapes () = Error (Outside_workspace path) in
  let rec strip_prefix prefix segs =
    match (prefix, segs) with
    | [], rest -> Some rest
    | p :: prefix, s :: segs when p = s -> strip_prefix prefix segs
    | _ -> None
  in
  let below_root =
    if Filename.is_relative path then Some (segments path)
    else strip_prefix (segments t.root) (segments path)
  in
  match below_root with
  | None -> escapes ()
  | Some segs ->
      let rec resolve_dots acc = function
        | [] -> Ok (List.rev acc)
        | ".." :: rest -> (
            match acc with
            | [] -> escapes ()
            | _ :: acc -> resolve_dots acc rest)
        | seg :: rest -> resolve_dots (seg :: acc) rest
      in
      resolve_dots [] segs

let absolute t segs =
  match segs with
  | [] -> t.root
  | _ -> Filename.concat t.root (String.concat "/" segs)

let path t segs =
  match segs with
  | [] -> t.dir
  | _ -> Eio.Path.(t.dir / String.concat "/" segs)

let resolve t path = Result.map (absolute t) (relative t path)

(* Eio's own rendering of an error, on one line. *)
let describe err =
  String.map (function '\n' -> ' ' | c -> c) (Format.asprintf "%a" Eio.Exn.pp_err err)

(* Classify an Eio error on [path]. A symlink leading out of the root shows
   up as [Permission_denied]. [Already_exists] only comes from [mkdirs], when
   a file stands where a directory should be. *)
let classify path (err : Eio.Exn.err) =
  match err with
  | Eio.Fs.E (Not_found _) -> Not_found path
  | Eio.Fs.E (Permission_denied _) -> Permission_denied path
  | Eio.Fs.E (Already_exists _) -> Not_a_directory path
  | Eio.Exn.X (Eio_unix.Unix_error (Unix.ENOTDIR, _, _)) -> Not_a_directory path
  | Eio.Exn.X (Eio_unix.Unix_error (Unix.EISDIR, _, _)) -> Is_a_directory path
  | Eio.Exn.X (Eio_unix.Unix_error (code, _, _)) ->
      Io_error { path; message = Unix.error_message code }
  | Eio.Fs.E File_too_large -> Io_error { path; message = "file too large" }
  | err -> Io_error { path; message = describe err }

(* Run a file operation, classifying Eio errors on [path]. *)
let guard path f =
  try Ok (f ()) with Eio.Io (err, _) -> Error (classify path err)

let take n xs =
  let rec loop n acc = function
    | _ when n <= 0 -> List.rev acc
    | [] -> List.rev acc
    | x :: xs -> loop (n - 1) (x :: acc) xs
  in
  loop n [] xs

let drop n xs =
  let rec loop n = function
    | xs when n <= 0 -> xs
    | [] -> []
    | _ :: xs -> loop (n - 1) xs
  in
  loop n xs

let error_to_json e =
  let kind, path, extra =
    match e with
    | Outside_workspace p -> ("outside_workspace", p, [])
    | Not_found p -> ("not_found", p, [])
    | Not_a_directory p -> ("not_a_directory", p, [])
    | Is_a_directory p -> ("is_a_directory", p, [])
    | Permission_denied p -> ("permission_denied", p, [])
    | Too_large p -> ("too_large", p, [])
    | Io_error { path; message } -> ("io_error", path, [ ("message", `String message) ])
    | Command_not_found c -> ("command_not_found", c, [])
    | Spawn_failed { command; message } -> ("spawn_failed", command, [ ("message", `String message) ])
    | Unknown_terminal id -> ("unknown_terminal", id, [])
    | Terminal_failed { id; message } -> ("terminal_failed", id, [ ("message", `String message) ])
  in
  `Assoc ([ ("kind", `String kind); ("path", `String path) ] @ extra)

let error_of_json json =
  let str k = Option.value (Acp.string_member k json) ~default:"" in
  let p = str "path" and message = str "message" in
  match str "kind" with
  | "outside_workspace" -> Outside_workspace p
  | "not_found" -> Not_found p
  | "not_a_directory" -> Not_a_directory p
  | "is_a_directory" -> Is_a_directory p
  | "permission_denied" -> Permission_denied p
  | "too_large" -> Too_large p
  | "command_not_found" -> Command_not_found p
  | "spawn_failed" -> Spawn_failed { command = p; message }
  | "unknown_terminal" -> Unknown_terminal p
  | "terminal_failed" -> Terminal_failed { id = p; message }
  | _ -> Io_error { path = p; message }

(* One fs/* operation through the helper, as the agent's user: [input] on
   its stdin, one JSON line back, {"ok": value} or {"error": error}. *)
let through_helper t helper ~requested args ~input =
  try
    Eio.Switch.run @@ fun sw ->
    let in_r, in_w = Eio.Process.pipe ~sw t.mgr in
    let out_r, out_w = Eio.Process.pipe ~sw t.mgr in
    let err_r, err_w = Eio.Process.pipe ~sw t.mgr in
    (* The helper's process on the workspace's switch, not this call's: a
       process's switch ending while it runs is Eio's kill, which fails on
       another user's process and then never reaps it (gsjee8gp). So if
       this call ends before the helper (a failure, a cancellation), the
       helper is killed here, through [t.signal] with [run_as], while its
       exit is not known, and Eio reaps it on [t.sw]. *)
    let proc =
      spawn ~sw:t.sw t.mgr ?run_as:t.run_as ~stdin:in_r ~stdout:out_w ~stderr:err_w
        (helper @ args @ [ "--root"; t.root; "--path"; requested ])
    in
    let exited = ref false in
    Eio.Fiber.fork ~sw:t.sw (fun () ->
        ignore (Eio.Process.await proc);
        exited := true);
    let kill () =
      Eio.Cancel.protect @@ fun () ->
      if not !exited then
        match t.signal with
        | Some signal -> ignore (signal (Eio.Process.pid proc) Sys.sigkill)
        | None -> ( try Eio.Process.signal proc Sys.sigkill with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ())
    in
    (fun body ->
      match body () with
      | v -> v
      | exception exn ->
          let bt = Printexc.get_raw_backtrace () in
          kill ();
          Printexc.raise_with_backtrace exn bt)
    @@ fun () ->
    Eio.Flow.close in_r;
    Eio.Flow.close out_w;
    Eio.Flow.close err_w;
    (* All three at once: the helper writes its whole answer before it
       exits, so its stdout must be read while we wait for the rest, or a
       long answer fills the pipe and it never ends (yd4ybfwk). *)
    let out = ref "" in
    Eio.Fiber.all
      [
        (fun () ->
          (try Eio.Flow.copy_string input in_w with Eio.Io _ -> ());
          Eio.Flow.close in_w);
        (fun () -> ignore (Eio.Buf_read.(of_flow ~max_size:(64 * 1024) err_r |> take_all)));
        (* A read's answer: at most [read_limit] bytes once encoded, and
           the rest of the line. *)
        (fun () -> out := Eio.Buf_read.(of_flow ~max_size:(read_limit + (64 * 1024)) out_r |> take_all));
      ];
    let out = !out in
    ignore (Eio.Process.await proc);
    match Yojson.Safe.from_string out with
    | `Assoc [ ("ok", v) ] -> Ok v
    | `Assoc [ ("error", e) ] -> Error (error_of_json e)
    | _ -> Error (Io_error { path = requested; message = "the file helper failed" })
    | exception Yojson.Json_error _ -> Error (Io_error { path = requested; message = "the file helper failed" })
  with
  | Eio.Io (err, _) -> Error (Io_error { path = requested; message = describe err })
  (* More output than ours ever is: the helper runs as the agent, whose
     processes may have taken it over. *)
  | Eio.Buf_read.Buffer_limit_exceeded -> Error (Io_error { path = requested; message = "the file helper failed" })

let read_text_file_here t ~path:requested ~line ~limit =
  Result.bind (relative t requested) @@ fun segs ->
  let file = path t segs in
  (* A whole file is refused by its size, before it is loaded: its
     encoding is at least as long. A part ([line], [limit]) is cut from the
     whole file, loaded first: a file larger than the sandbox's memory is
     the agent's own limit to hit (in a sandbox, the helper runs as the
     agent). *)
  let answer () =
    if line = None && limit = None && Optint.Int63.to_int (Eio.Path.stat ~follow:true file).size > read_limit then
      None
    else
      let content = Eio.Path.load file in
      match (line, limit) with
      | None, None -> Some content
      | _ ->
          let lines = String.split_on_char '\n' content in
          let start = max 0 (Option.value line ~default:1 - 1) in
          let count = Option.value limit ~default:(List.length lines) in
          Some (String.concat "\n" (take count (drop start lines)))
  in
  Result.bind (guard requested answer) @@ function
  | Some answer when json_length answer <= read_limit -> Ok answer
  | _ -> Error (Too_large requested)

let write_text_file_here t ~path:requested ~content =
  Result.bind (relative t requested) @@ fun segs ->
  match List.rev segs with
  | [] -> Error (Is_a_directory requested)
  | _ :: rev_parent ->
      guard requested @@ fun () ->
      let parent = List.rev rev_parent in
      if parent <> [] then
        Eio.Path.mkdirs ~exists_ok:true ~perm:0o755 (path t parent);
      Eio.Path.save ~create:(`Or_truncate 0o644) (path t segs) content

let read_text_file t ~path ~line ~limit =
  match t.fs_helper with
  | None -> read_text_file_here t ~path ~line ~limit
  | Some helper ->
      let opt k = function Some n -> [ k; string_of_int n ] | None -> [] in
      Result.bind
        (through_helper t helper ~requested:path ([ "read" ] @ opt "--line" line @ opt "--limit" limit) ~input:"")
        (function `String s -> Ok s | _ -> Error (Io_error { path; message = "the file helper failed" }))

let write_text_file t ~path ~content =
  match t.fs_helper with
  | None -> write_text_file_here t ~path ~content
  | Some helper -> Result.map ignore (through_helper t helper ~requested:path [ "write" ] ~input:content)

let append_output terminal chunk =
  Buffer.add_string terminal.buffer chunk;
  if Buffer.length terminal.buffer > terminal.limit then (
    terminal.truncated <- true;
    let s = Buffer.contents terminal.buffer in
    let keep = max 0 terminal.limit in
    let start = String.length s - keep in
    Buffer.clear terminal.buffer;
    Buffer.add_substring terminal.buffer s start keep)

(* The directory a terminal starts in, checked up front so a bad [cwd] is
   reported as such rather than as a spawn failure. *)
let cwd_dir t cwd =
  Result.bind (relative t cwd) @@ fun segs ->
  let dir = path t segs in
  match Eio.Path.kind ~follow:true dir with
  | `Directory -> Ok dir
  | `Not_found -> Error (Not_found cwd)
  | _ -> Error (Not_a_directory cwd)
  | exception Eio.Io (err, _) -> Error (classify cwd err)

(* A terminal's own fiber: what goes wrong in it is its own, and never
   reaches the switch, which is agentd's (C8). *)
let guarded what f =
  try f () with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | exn -> Logs.warn (fun m -> m "terminal %s: %s" what (Printexc.to_string exn))

(* A terminal killed while agentd's wrapper still runs it as root, before
   it becomes the agent (ynjf6zhy): the helper, as the agent, gets EPERM.
   Tried again, every 50 ms for at most 1 s, while its exit is not known:
   the wrapper's window is a few system calls. *)
let not_permitted_tries = 20
let not_permitted_wait = 0.05

let start_terminal t ?cgroup ~command ~args ~env ~cwd ~output_byte_limit () =
  let id = Printf.sprintf "term-%d" t.next_terminal in
  t.next_terminal <- t.next_terminal + 1;
  let stdout_source, stdout_sink = Eio.Process.pipe ~sw:t.sw t.mgr in
  let stderr_source, stderr_sink = Eio.Process.pipe ~sw:t.sw t.mgr in
  let terminal =
    {
      id;
      buffer = Buffer.create 1024;
      (* At most the workspace's own limit: a client cannot make a
         terminal keep unbounded output, nor a negative amount (C8). *)
      limit =
        (match output_byte_limit with
        | Some n -> max 0 (min n t.output_limit)
        | None -> t.output_limit);
      truncated = false;
      incomplete = [];
      exit = None;
      waiters = [];
      kill_proc = (fun () -> ());
      released = false;
    }
  in
  (* The terminal's own stdin: empty. *)
  let stdin_source, stdin_sink = Eio.Process.pipe ~sw:t.sw t.mgr in
  Eio.Flow.close stdin_sink;
  let proc =
    match (cgroup, t.run_as, t.enter_cgroup) with
    | None, _, _ ->
        spawn ~sw:t.sw t.mgr ?run_as:t.run_as ~cwd ~env ~stdin:stdin_source ~stdout:stdout_sink
          ~stderr:stderr_sink (command :: args)
    | Some dir, Some r, Some wrapper ->
        (* Through agentd's wrapper, started with our rights: it enters
           [dir], which needs root (the move's common ancestor is the
           sandbox's root cgroup), then becomes [r] and executes the
           command, looked up here so that a missing one is still
           [Command_not_found]. The user is always [r]'s: no caller can
           start an agent's command as root. *)
        let executable =
          match find_executable command with
          | Some e -> e
          | None -> raise (Eio.Process.err (Eio.Process.Executable_not_found command))
        in
        (Eio.Process.spawn ~sw:t.sw t.mgr ~cwd ~stdin:stdin_source ~stdout:stdout_sink ~stderr:stderr_sink
           ~env:(environment ~run_as:r env)
           ([ wrapper; "enter-cgroup"; "--existing"; "--agent-user"; r.user; dir; "--"; executable ] @ args)
          :> Eio_unix.Process.ty Eio.Resource.t)
    | Some _, _, _ -> invalid_arg "Workspace.create_terminal: a cgroup needs the agent's user and agentd's enter-cgroup"
  in
  Eio.Flow.close stdin_source;
  (* Only while its exit is not known: once reaped, its pid may be
     another process's. (Eio's own signal goes through a pidfd, immune to
     that; [t.signal], by number, is not. Between the reaping and
     [terminal.exit] being set, the pid is not checked: a window of one
     fiber switch.) *)
  terminal.kill_proc <-
    (fun () ->
      if terminal.exit = None then
        match t.signal with
        | Some signal ->
            let rec send tries =
              match signal (Eio.Process.pid proc) Sys.sigkill with
              | `Not_permitted when cgroup <> None && tries > 0 ->
                  Eio_unix.sleep not_permitted_wait;
                  if terminal.exit = None then send (tries - 1)
              | `Not_permitted when cgroup <> None ->
                  Logs.warn (fun m -> m "terminal %s: not permitted to kill it for %gs" id
                    (float not_permitted_tries *. not_permitted_wait))
              | _ -> ()
            in
            send not_permitted_tries
        | None -> (
            try Eio.Process.signal proc Sys.sigkill with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ()));
  Hashtbl.replace t.terminals id terminal;
  (* The child holds its own copies of the write ends; close ours so the
     readers see EOF when the child exits. *)
  Eio.Flow.close stdout_sink;
  Eio.Flow.close stderr_sink;
  (* A stream's reader. One that fails records it ([incomplete]: what
     followed is missing) and closes its end of the pipe: nobody reads it
     any more, and a child still writing to it gets EPIPE or SIGPIPE
     rather than block on a full pipe and never exit (rg8pgbe3). A
     cancellation stays one. Either way [finished] is resolved, so that
     the exit is still reported. *)
  let read_output name source =
    let finished, resolver = Eio.Promise.create () in
    Eio.Fiber.fork ~sw:t.sw (fun () ->
        let buf = Cstruct.create 4096 in
        let rec loop () =
          match t.read (source :> Eio.Flow.source_ty Eio.Resource.t) buf with
          | n ->
              append_output terminal (Cstruct.to_string ~len:n buf);
              loop ()
          | exception End_of_file -> ()
          | exception (Eio.Cancel.Cancelled _ as e) -> raise e
          | exception exn ->
              let why = Log_text.shown ~max:200 (Printexc.to_string exn) in
              Logs.warn (fun m -> m "terminal %s: reading its %s failed: %s" id name why);
              terminal.incomplete <- terminal.incomplete @ [ (name, why) ];
              (try Eio.Flow.close source with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ())
        in
        Fun.protect
          ~finally:(fun () -> Eio.Promise.resolve resolver ())
          (fun () -> guarded (id ^ " " ^ name) loop));
    finished
  in
  let stdout_done = read_output "stdout" stdout_source in
  let stderr_done = read_output "stderr" stderr_source in
  (* The exit fiber. Its result is computed first, every failure but a
     cancellation an [Error] (afwc4k9b); recording it and resolving the
     waiters come after, where nothing can fail, so no waiter is ever left
     waiting. An await that failed leaves the process's state unknown: it
     is killed, best effort, and reported as ended in an unknown way. *)
  Eio.Fiber.fork ~sw:t.sw (fun () ->
      let result =
        match t.await proc with
        | status ->
            (* Report the exit only once all output has been captured, so
               wait_for_exit followed by output never loses data. *)
            Eio.Promise.await stdout_done;
            Eio.Promise.await stderr_done;
            Ok (match status with `Exited code -> Exited code | `Signaled signal -> Signaled signal)
        | exception (Eio.Cancel.Cancelled _ as e) -> raise e
        | exception exn ->
            let message = Log_text.shown ~max:500 (Printexc.to_string exn) in
            Logs.warn (fun m -> m "terminal %s: its exit could not be awaited: %s" id message);
            terminal.kill_proc ();
            Error message
      in
      terminal.exit <- Some result;
      let answer = Result.map_error (fun message -> Terminal_failed { id; message }) result in
      List.iter (fun resolver -> ignore (Eio.Promise.try_resolve resolver answer)) terminal.waiters;
      terminal.waiters <- []);
  id

let create_terminal ?cgroup t ~command ~args ~env ~cwd ~output_byte_limit =
  if cgroup <> None && (t.run_as = None || t.enter_cgroup = None) then
    invalid_arg "Workspace.create_terminal: a cgroup needs the agent's user and agentd's enter-cgroup";
  let cwd = Option.value cwd ~default:t.root in
  Result.bind (cwd_dir t cwd) @@ fun cwd ->
  try Ok (start_terminal t ?cgroup ~command ~args ~env ~cwd ~output_byte_limit ()) with
  | Eio.Io (Eio.Process.E (Executable_not_found _), _) ->
      Error (Command_not_found command)
  | Eio.Io (err, _) -> Error (Spawn_failed { command; message = describe err })

let find t id =
  match Hashtbl.find_opt t.terminals id with
  | Some terminal -> Ok terminal
  | None -> Error (Unknown_terminal id)

(* The text [output] appends when a stream's reading failed: not the
   process's, so fixed in form and unmistakable, one line per stream. *)
let incomplete_marker streams =
  String.concat ""
    (List.map
       (fun (stream, why) -> Printf.sprintf "\n[agentd: reading the terminal's %s failed (%s); what followed is missing]\n" stream why)
       streams)

let output t ~terminal_id =
  match find t terminal_id with
  | Error e -> Error e
  | Ok terminal ->
      let exit = match terminal.exit with Some (Ok e) -> Some e | Some (Error _) -> Some Unknown | None -> None in
      (* Not stored in the buffer, so that its limit never cuts it. *)
      Ok
        ( Buffer.contents terminal.buffer ^ incomplete_marker terminal.incomplete,
          terminal.truncated || terminal.incomplete <> [],
          exit )

let wait_for_exit t ~terminal_id =
  match find t terminal_id with
  | Error e -> Error e
  | Ok terminal -> (
      match terminal.exit with
      | Some (Ok exit) -> Ok exit
      | Some (Error message) -> Error (Terminal_failed { id = terminal_id; message })
      | None ->
          let promise, resolver = Eio.Promise.create () in
          terminal.waiters <- resolver :: terminal.waiters;
          Eio.Promise.await promise)

let kill t ~terminal_id =
  match find t terminal_id with
  | Error e -> Error e
  | Ok terminal ->
      terminal.kill_proc ();
      Ok ()

let release t ~terminal_id =
  match find t terminal_id with
  | Error e -> Error e
  | Ok terminal ->
      terminal.released <- true;
      terminal.kill_proc ();
      Hashtbl.remove t.terminals terminal_id;
      Ok ()

let running_terminals t = Hashtbl.fold (fun _ terminal n -> if terminal.exit = None then n + 1 else n) t.terminals 0

let close_all ~(clock : _ Eio.Time.clock) t =
  let running = Hashtbl.fold (fun _ terminal acc -> if terminal.exit = None then terminal :: acc else acc) t.terminals [] in
  List.iter (fun terminal -> terminal.kill_proc ()) running;
  Hashtbl.clear t.terminals;
  (* Their exits, so that the switch's end has nothing left to kill (which
     it could not, run as another user: gsjee8gp). *)
  ignore
    (Eio.Time.with_timeout clock close_all_wait (fun () ->
         List.iter
           (fun terminal ->
             if terminal.exit = None then (
               let promise, resolver = Eio.Promise.create () in
               terminal.waiters <- resolver :: terminal.waiters;
               ignore (Eio.Promise.await promise)))
           running;
         Ok ()))
