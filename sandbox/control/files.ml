(* Files control writes in its state directory. *)

let message = function
  | Sys_error e -> e
  | Unix.Unix_error (e, f, arg) ->
      Printf.sprintf "%s%s: %s" f (if arg = "" then "" else " " ^ arg) (Unix.error_message e)
  | e -> Printexc.to_string e

(* [write_private path contents]: a file only we can read, written whole or
   not at all. The contents go to a new file beside [path] (mode 0o600),
   which is then renamed over it: a reader sees the old file or the new one,
   never a part, and a failure (a full disk) leaves the old one, if any,
   and no temporary file. The flush is explicit, since closing the channel
   would hide its failure. *)
let write_private path contents =
  match
    Filename.temp_file ~temp_dir:(Filename.dirname path) ("." ^ Filename.basename path ^ ".") ".tmp"
  with
  | exception (Sys_error _ as e) -> Error (message e)
  | tmp -> (
      match
        Out_channel.with_open_gen [ Open_wronly; Open_trunc; Open_binary ] 0o600 tmp (fun oc ->
            output_string oc contents;
            Out_channel.flush oc);
        Unix.rename tmp path
      with
      | () -> Ok ()
      | exception ((Sys_error _ | Unix.Unix_error _) as e) ->
          (try Sys.remove tmp with Sys_error _ -> ());
          Error (message e))
