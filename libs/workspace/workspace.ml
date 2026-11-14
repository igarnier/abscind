(** Workspace confinement, text file access, and terminal execution.

    This is the "client side" of ACP's [fs/*] and [terminal/*] methods. It lives
    inside the sandbox; the real isolation boundary is still the container. The
    path checks here are defence in depth and keep a confused agent inside the
    session's worktree. *)

type exit_status = int option * string option
(* [exit_code, signal_name] *)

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

type 'a t = {
  root : string;
  fs : Eio.Fs.dir_ty Eio.Path.t;
  sw : Eio.Switch.t;
  mgr : 'a Eio.Process.mgr;
  terminals : (string, terminal) Hashtbl.t;
  mutable next_terminal : int;
  output_limit : int;
}

let starts_with ~prefix s =
  let lp = String.length prefix in
  String.length s >= lp && String.sub s 0 lp = prefix

let create ~sw ~fs ~mgr ~root ~output_limit =
  let root = Unix.realpath root in
  {
    root;
    fs;
    sw;
    mgr;
    terminals = Hashtbl.create 4;
    next_terminal = 1;
    output_limit;
  }

let root t = t.root

(* Lexically remove "." and ".." segments from an absolute path. *)
let normalize absolute =
  let segments =
    String.split_on_char '/' absolute
    |> List.fold_left
         (fun acc segment ->
           match segment with
           | "" | "." -> acc
           | ".." -> ( match acc with [] -> [] | _ :: rest -> rest)
           | s -> s :: acc)
         []
  in
  "/" ^ String.concat "/" (List.rev segments)

(* Resolve symlinks in the longest existing prefix of a normalized path and
   append the missing suffix. The suffix contains no "..", and components that
   do not exist cannot be symlinks, so the result is the path that a write
   would actually touch. *)
let rec realpath_prefix path =
  try Unix.realpath path
  with Unix.Unix_error (Unix.ENOENT, _, _) ->
    let parent = Filename.dirname path in
    if parent = path then path
    else Filename.concat (realpath_prefix parent) (Filename.basename path)

let resolve t path =
  let absolute =
    if Filename.is_relative path then Filename.concat t.root path else path
  in
  match realpath_prefix (normalize absolute) with
  | exception Unix.Unix_error (err, _, _) ->
      Error (Printf.sprintf "cannot resolve %s: %s" path (Unix.error_message err))
  | real ->
      if
        real = t.root
        || starts_with ~prefix:(t.root ^ Filename.dir_sep) real
      then Ok real
      else Error (Printf.sprintf "path escapes workspace: %s" path)

let rec mkdir_p path =
  if path = "/" || path = "." || path = "" then ()
  else if Sys.file_exists path then ()
  else (
    mkdir_p (Filename.dirname path);
    try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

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

let read_text_file t ~path ~line ~limit =
  match resolve t path with
  | Error e -> Error e
  | Ok path -> (
      try
        let content = In_channel.with_open_bin path In_channel.input_all in
        let lines = String.split_on_char '\n' content in
        let start = max 0 (Option.value line ~default:1 - 1) in
        let count = Option.value limit ~default:(List.length lines) in
        Ok (String.concat "\n" (take count (drop start lines)))
      with Sys_error e -> Error e)

let write_text_file t ~path ~content =
  match resolve t path with
  | Error e -> Error e
  | Ok path -> (
      try
        mkdir_p (Filename.dirname path);
        Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc content);
        Ok ()
      with Sys_error e -> Error e)

let append_output terminal chunk =
  Buffer.add_string terminal.buffer chunk;
  if Buffer.length terminal.buffer > terminal.limit then (
    terminal.truncated <- true;
    let s = Buffer.contents terminal.buffer in
    let keep = terminal.limit in
    let start = String.length s - keep in
    Buffer.clear terminal.buffer;
    Buffer.add_substring terminal.buffer s start keep)

let path_of_abs t absolute =
  (* [Eio.Stdenv.fs] is rooted at the filesystem root; the path operator
     replaces the base when the step is absolute. *)
  Eio.Path.( / ) t.fs absolute

let create_terminal t ~command ~args ~env ~cwd ~output_byte_limit =
  let cwd =
    match cwd with Some cwd -> cwd | None -> t.root
  in
  match resolve t cwd with
  | Error e -> Error e
  | Ok cwd ->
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
        Eio.Process.spawn ~sw:t.sw t.mgr ~cwd:(path_of_abs t cwd)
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
            | `Exited code -> (Some code, None)
            | `Signaled signal -> (None, Some (string_of_int signal))
          in
          terminal.exit <- Some exit;
          List.iter
            (fun resolver ->
              try Eio.Promise.resolve resolver exit with Invalid_argument _ -> ())
            terminal.waiters;
          terminal.waiters <- []);
      Ok id

let find t id =
  match Hashtbl.find_opt t.terminals id with
  | Some terminal -> Ok terminal
  | None -> Error (Printf.sprintf "unknown terminal: %s" id)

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
