(* Files control writes in its state directory. *)

let message = function
  | Sys_error e -> e
  | Unix.Unix_error (e, f, arg) ->
      Printf.sprintf "%s%s: %s" f (if arg = "" then "" else " " ^ arg) (Unix.error_message e)
  | e -> Printexc.to_string e

let rec write_all fd s off =
  if off < String.length s then write_all fd s (off + Unix.write_substring fd s off (String.length s - off))

(* Best effort: a directory that cannot be synced still has the file. *)
let sync_dir dir =
  match Unix.openfile dir [ Unix.O_RDONLY; Unix.O_CLOEXEC ] 0 with
  | exception Unix.Unix_error _ -> ()
  | fd -> Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> try Unix.fsync fd with Unix.Unix_error _ -> ())

(* The temporary files of [write]: a leading dot and [.tmp]. *)
let is_temporary name = String.length name > 4 && name.[0] = '.' && Filename.check_suffix name ".tmp"

(* [write ~perm path contents]: a file written whole or not at all, of mode
   [perm]. The contents go to a new file beside [path] (0o600 until it is
   whole), synced, which is then renamed over it, and the directory is
   synced: a reader sees the old file or the new one, never a part, also
   after a crash. A failure (a full disk) leaves the old one, if any, and no
   temporary file; a crash between the two may leave the temporary file,
   which [remove_temporaries] removes. *)
let write ~perm path contents =
  let dir = Filename.dirname path in
  match Filename.temp_file ~temp_dir:dir ("." ^ Filename.basename path ^ ".") ".tmp" with
  | exception (Sys_error _ as e) -> Error (message e)
  | tmp -> (
      match
        let fd = Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_TRUNC; Unix.O_CLOEXEC ] 0o600 in
        Fun.protect
          ~finally:(fun () -> Unix.close fd)
          (fun () ->
            write_all fd contents 0;
            Unix.fchmod fd perm;
            Unix.fsync fd);
        Unix.rename tmp path
      with
      | () ->
          sync_dir dir;
          Ok ()
      | exception ((Sys_error _ | Unix.Unix_error _) as e) ->
          (try Sys.remove tmp with Sys_error _ -> ());
          Error (message e))

(* A file only we can read. *)
let write_private = write ~perm:0o600

let remove path =
  match Unix.unlink path with
  | () | (exception Unix.Unix_error (Unix.ENOENT, _, _)) -> Ok ()
  | exception (Unix.Unix_error _ as e) -> Error (message e)

(* Removes the temporary files a crash of [write] left in [dir].
   Only for a directory no one else writes to at the time. *)
let remove_temporaries dir =
  match Sys.readdir dir with
  | exception Sys_error _ -> ()
  | names ->
      Array.iter
        (fun name ->
          if is_temporary name then try Sys.remove (Filename.concat dir name) with Sys_error _ -> ())
        names
