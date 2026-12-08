(* Small functions of the standard library's kind, used all over control.
   Everything here is for use elsewhere, so there is no interface to it. *)

(* --- Small helpers ------------------------------------------------------ *)

let random_hex bytes =
  In_channel.with_open_bin "/dev/urandom" (fun ic ->
      let raw = really_input_string ic bytes in
      String.concat ""
        (List.init bytes (fun i -> Printf.sprintf "%02x" (Char.code raw.[i]))))

let rec mkdir_p path perm =
  if not (Sys.file_exists path) then (
    mkdir_p (Filename.dirname path) perm;
    try Unix.mkdir path perm with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let rec rm_rf path =
  match Unix.lstat path with
  | { Unix.st_kind = Unix.S_DIR; _ } ->
      Array.iter (fun f -> rm_rf (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Unix.unlink path
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let write_private = Files.write_private

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec at i = i + ln <= lh && (String.sub haystack i ln = needle || at (i + 1)) in
  at 0

let member = Json_member.member
let string_member = Json_member.string_member

let iso8601 t =
  let tm = Unix.gmtime t in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ" (tm.tm_year + 1900) (tm.tm_mon + 1)
    tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec

let lines s = String.split_on_char '\n' s |> List.map String.trim |> List.filter (( <> ) "")

let read_file path =
  match In_channel.with_open_bin path In_channel.input_all with
  | s -> Some s
  | exception Sys_error _ -> None
