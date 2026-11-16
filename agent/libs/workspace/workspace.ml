(** Text file access and terminal execution for ACP's [fs/*] and [terminal/*]
    methods, relative to a workspace root.

    Paths are checked in two steps: [relative] rejects paths that lexically
    leave the root, then every access goes through an Eio directory handle
    opened on the root, which refuses to follow [..] or symlinks out of it.
    This catches agent mistakes; it is not a security boundary (terminal
    commands are unrestricted), the container is. *)

type exit_status = Acp.exit_status = Exited of int | Signaled of int

type error =
  | Outside_workspace of string
  | Not_found of string
  | Not_a_directory of string
  | Is_a_directory of string
  | Permission_denied of string
  | Io_error of { path : string; message : string }
  | Command_not_found of string
  | Spawn_failed of { command : string; message : string }
  | Unknown_terminal of string

let error_message = function
  | Outside_workspace path -> path ^ ": path leads outside the workspace"
  | Not_found path -> path ^ ": no such file or directory"
  | Not_a_directory path -> path ^ ": not a directory"
  | Is_a_directory path -> path ^ ": is a directory"
  | Permission_denied path ->
      path ^ ": permission denied (or a symlink leads out of the workspace)"
  | Io_error { path; message } -> path ^ ": " ^ message
  | Command_not_found command -> command ^ ": command not found"
  | Spawn_failed { command; message } -> command ^ ": " ^ message
  | Unknown_terminal id -> "unknown terminal: " ^ id

type terminal = {
  id : string;
  buffer : Buffer.t;
  limit : int;
  mutable truncated : bool;
  mutable exit : exit_status option;
  mutable waiters : exit_status Eio.Promise.u list;
  mutable kill_proc : unit -> unit;
  mutable released : bool;
}

type t = {
  root : string;  (* Canonical absolute path of the root. *)
  dir : Eio.Fs.dir_ty Eio.Path.t;
      (* The root opened as a directory. Paths below it cannot escape it. *)
  sw : Eio.Switch.t;  (* Owns terminal processes and their readers. *)
  mgr : [ `Generic ] Eio.Process.mgr_ty Eio.Resource.t;
  terminals : (string, terminal) Hashtbl.t;
  mutable next_terminal : int;
  output_limit : int;  (* Default output bytes kept per terminal. *)
}

let create ~sw ~fs ~mgr ~root ~output_limit =
  let root = Unix.realpath root in
  {
    root;
    dir = (Eio.Path.open_dir ~sw Eio.Path.(fs / root) :> Eio.Fs.dir_ty Eio.Path.t);
    sw;
    mgr = (mgr :> [ `Generic ] Eio.Process.mgr_ty Eio.Resource.t);
    terminals = Hashtbl.create 4;
    next_terminal = 1;
    output_limit;
  }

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

let read_text_file t ~path:requested ~line ~limit =
  Result.bind (relative t requested) @@ fun segs ->
  guard requested @@ fun () ->
  let content = Eio.Path.load (path t segs) in
  match (line, limit) with
  | None, None -> content
  | _ ->
      let lines = String.split_on_char '\n' content in
      let start = max 0 (Option.value line ~default:1 - 1) in
      let count = Option.value limit ~default:(List.length lines) in
      String.concat "\n" (take count (drop start lines))

let write_text_file t ~path:requested ~content =
  Result.bind (relative t requested) @@ fun segs ->
  match List.rev segs with
  | [] -> Error (Is_a_directory requested)
  | _ :: rev_parent ->
      guard requested @@ fun () ->
      let parent = List.rev rev_parent in
      if parent <> [] then
        Eio.Path.mkdirs ~exists_ok:true ~perm:0o755 (path t parent);
      Eio.Path.save ~create:(`Or_truncate 0o644) (path t segs) content

let append_output terminal chunk =
  Buffer.add_string terminal.buffer chunk;
  if Buffer.length terminal.buffer > terminal.limit then (
    terminal.truncated <- true;
    let s = Buffer.contents terminal.buffer in
    let keep = terminal.limit in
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

let start_terminal t ~command ~args ~env ~cwd ~output_byte_limit =
  let id = Printf.sprintf "term-%d" t.next_terminal in
  t.next_terminal <- t.next_terminal + 1;
  let stdout_source, stdout_sink = Eio.Process.pipe ~sw:t.sw t.mgr in
  let stderr_source, stderr_sink = Eio.Process.pipe ~sw:t.sw t.mgr in
  let terminal =
    {
      id;
      buffer = Buffer.create 1024;
      limit = Option.value output_byte_limit ~default:t.output_limit;
      truncated = false;
      exit = None;
      waiters = [];
      kill_proc = (fun () -> ());
      released = false;
    }
  in
  let env =
    (* Drop inherited entries that are overridden: with duplicates,
       getenv returns the first match and the override would be lost. *)
    let overridden entry =
      match String.index_opt entry '=' with
      | Some i -> List.mem_assoc (String.sub entry 0 i) env
      | None -> false
    in
    let base =
      Unix.environment () |> Array.to_list
      |> List.filter (fun entry -> not (overridden entry))
    in
    let overrides = List.map (fun (k, v) -> k ^ "=" ^ v) env in
    Array.of_list (base @ overrides)
  in
  let proc =
    Eio.Process.spawn ~sw:t.sw t.mgr ~cwd
      ~stdin:(Eio.Flow.string_source "")
      ~stdout:stdout_sink ~stderr:stderr_sink ~env
      (command :: args)
  in
  terminal.kill_proc <-
    (fun () ->
      try Eio.Process.signal proc Sys.sigkill with _ -> ());
  Hashtbl.replace t.terminals id terminal;
  (* The child holds its own copies of the write ends; close ours so the
     readers see EOF when the child exits. *)
  Eio.Flow.close stdout_sink;
  Eio.Flow.close stderr_sink;
  let read_output source =
    let finished, resolver = Eio.Promise.create () in
    Eio.Fiber.fork ~sw:t.sw (fun () ->
        let buf = Cstruct.create 4096 in
        let rec loop () =
          match Eio.Flow.single_read source buf with
          | n ->
              append_output terminal (Cstruct.to_string ~len:n buf);
              loop ()
          | exception End_of_file -> ()
        in
        Fun.protect
          ~finally:(fun () -> Eio.Promise.resolve resolver ())
          loop);
    finished
  in
  let stdout_done = read_output stdout_source in
  let stderr_done = read_output stderr_source in
  Eio.Fiber.fork ~sw:t.sw (fun () ->
      let status = Eio.Process.await proc in
      (* Report the exit only once all output has been captured, so
         wait_for_exit followed by output never loses data. *)
      Eio.Promise.await stdout_done;
      Eio.Promise.await stderr_done;
      let exit =
        match status with
        | `Exited code -> Exited code
        | `Signaled signal -> Signaled signal
      in
      terminal.exit <- Some exit;
      List.iter
        (fun resolver ->
          try Eio.Promise.resolve resolver exit with Invalid_argument _ -> ())
        terminal.waiters;
      terminal.waiters <- []);
  id

let create_terminal t ~command ~args ~env ~cwd ~output_byte_limit =
  let cwd = Option.value cwd ~default:t.root in
  Result.bind (cwd_dir t cwd) @@ fun cwd ->
  try Ok (start_terminal t ~command ~args ~env ~cwd ~output_byte_limit) with
  | Eio.Io (Eio.Process.E (Executable_not_found _), _) ->
      Error (Command_not_found command)
  | Eio.Io (err, _) -> Error (Spawn_failed { command; message = describe err })

let find t id =
  match Hashtbl.find_opt t.terminals id with
  | Some terminal -> Ok terminal
  | None -> Error (Unknown_terminal id)

let output t ~terminal_id =
  match find t terminal_id with
  | Error e -> Error e
  | Ok terminal ->
      Ok (Buffer.contents terminal.buffer, terminal.truncated, terminal.exit)

let wait_for_exit t ~terminal_id =
  match find t terminal_id with
  | Error e -> Error e
  | Ok terminal -> (
      match terminal.exit with
      | Some exit -> Ok exit
      | None ->
          let promise, resolver = Eio.Promise.create () in
          terminal.waiters <- resolver :: terminal.waiters;
          Ok (Eio.Promise.await promise))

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

let close_all t =
  Hashtbl.iter (fun _ terminal -> terminal.kill_proc ()) t.terminals;
  Hashtbl.clear t.terminals
