(* The pipeline's own state, in var/ under the directory it runs from
   (OCurrent's state_dir), and what it says of a base (B1, B3).

   OCurrent restores every recorded result when the pipeline starts: an
   Error as an Error, for good (there is no web UI here to ask for a
   rebuild); a build as built, though its image may since be gone; a tag
   as done, though it may since name another image. [repair] marks those
   for a rebuild before the engine starts. *)

(* --- One pipeline per state directory ------------------------------------ *)

(* Held while the process runs: a second pipeline on the same var/ would
   build and tag with the first, on one sqlite file. The file holds the
   holder's pid, for the refusal's message. *)
let lock dir =
  let path = Filename.concat dir "pipeline.lock" in
  let fd = Unix.openfile path [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_CLOEXEC ] 0o644 in
  match Unix.lockf fd Unix.F_TLOCK 0 with
  | () ->
      Unix.ftruncate fd 0;
      let pid = string_of_int (Unix.getpid ()) ^ "\n" in
      ignore (Unix.write_substring fd pid 0 (String.length pid));
      Ok fd
  | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EACCES), _, _) ->
      let holder =
        match In_channel.with_open_text path In_channel.input_line with
        | Some pid -> "pid " ^ String.trim pid
        | None | (exception Sys_error _) -> "another process"
      in
      Unix.close fd;
      Error (Printf.sprintf "another pipeline (%s) uses %s; stop it first" holder dir)

(* --- Results restored from the database ---------------------------------- *)

(* What [podman image exists] said: only exit 1 is "absent"; anything else
   (125: Podman or the connection failed) is not knowing, which leaves the
   record alone: an unreachable machine must not rebuild everything. Control
   reads it the same way (Podman.exists). *)
type exists = Present | Absent | Unknown of string

let exists_of_status = function
  | Unix.WEXITED 0 -> Present
  | Unix.WEXITED 1 -> Absent
  | Unix.WEXITED n -> Unknown (Printf.sprintf "exit %d" n)
  | Unix.WSIGNALED n | Unix.WSTOPPED n -> Unknown (Printf.sprintf "signal %d" n)

(* The connection a recorded key names ({"connection": null | "NAME", …},
   as current_podman writes its keys). *)
let connection_of_key key =
  match Yojson.Safe.from_string key with
  | `Assoc fields -> (
      match List.assoc_opt "connection" fields with Some (`String c) -> Some (Some c) | Some `Null -> Some None | _ -> None)
  | _ -> None
  | exception Yojson.Json_error _ -> None

let podman_image_exists ?connection id =
  let args = (match connection with Some c -> [ "--connection"; c ] | None -> []) @ [ "image"; "exists"; id ] in
  let null = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0 in
  Fun.protect ~finally:(fun () -> Unix.close null) @@ fun () ->
  match Unix.create_process "podman" (Array.of_list ("podman" :: args)) null null null with
  | pid -> exists_of_status (snd (Unix.waitpid [] pid))
  | exception Unix.Unix_error (e, _, _) -> Unknown (Unix.error_message e)

type repaired = { failed : int; tags : int; resolutions : int; gone : string list; unknown : (string * string) list }

let rows db sql params =
  let stmt = Sqlite3.prepare db sql in
  Fun.protect ~finally:(fun () -> ignore (Sqlite3.finalize stmt)) @@ fun () -> Current.Db.query stmt params

let exec db sql params =
  let stmt = Sqlite3.prepare db sql in
  Fun.protect ~finally:(fun () -> ignore (Sqlite3.finalize stmt)) @@ fun () ->
  Current.Db.exec stmt params;
  Sqlite3.changes db

(* Before the engine starts, on OCurrent's table "cache" (op, key, ok,
   outcome, rebuild…: Current_cache.Db; its rebuild flag is what the web
   UI's "rebuild" sets, and a restore honours it):
   - every failed result, of whatever op: errors do not outlive a run;
   - every tag (op [tag_op]), successes included: tagging is cheap and
     idempotent, and a tag may since have been moved or removed;
   - given [resolve_op] (a --once run), every tag resolution: its
     restored answer may be days old, and the summary states the bases as
     of the run (the watching mode keeps its weekly schedule);
   - every build (op [build_op]) whose image ([image_exists] says) is
     absent; one it could not ask about is left, and reported. *)
let repair ?(image_exists = podman_image_exists) ?resolve_op ~build_op ~tag_op db =
  let failed = exec db "UPDATE cache SET rebuild = 1 WHERE ok = 0 AND rebuild = 0" [] in
  let tags = exec db "UPDATE cache SET rebuild = 1 WHERE op = ? AND rebuild = 0" [ Sqlite3.Data.TEXT tag_op ] in
  let resolutions =
    match resolve_op with
    | None -> 0
    | Some op -> exec db "UPDATE cache SET rebuild = 1 WHERE op = ? AND rebuild = 0" [ Sqlite3.Data.TEXT op ]
  in
  (* The key is bound back as read (OCurrent stores it as a BLOB, and a
     BLOB never equals the same bytes as TEXT in sqlite). *)
  let built =
    rows db "SELECT key, outcome FROM cache WHERE op = ? AND ok = 1 AND rebuild = 0" [ Sqlite3.Data.TEXT build_op ]
    |> List.filter_map (function
         | [ (Sqlite3.Data.TEXT k | Sqlite3.Data.BLOB k) as key; (Sqlite3.Data.TEXT id | Sqlite3.Data.BLOB id) ] ->
             Some (k, key, String.trim id)
         | _ -> None)
  in
  let gone, unknown =
    List.fold_left
      (fun (gone, unknown) (k, key, id) ->
        match connection_of_key k with
        | None -> (gone, (id, "its key names no connection") :: unknown)
        | Some connection -> (
            match image_exists ?connection id with
            | Present -> (gone, unknown)
            | Absent -> (
                match exec db "UPDATE cache SET rebuild = 1 WHERE op = ? AND key = ?" [ Sqlite3.Data.TEXT build_op; key ] with
                | 0 -> (gone, (id, "absent, but its record could not be marked") :: unknown)
                | _ -> (id :: gone, unknown))
            | Unknown e -> (gone, (id, e) :: unknown)))
      ([], []) built
  in
  { failed; tags; resolutions; gone = List.rev gone; unknown = List.rev unknown }

(* --- A base against its tag (B3) ----------------------------------------- *)

type freshness =
  | Current_base of string  (** The tag resolves to the committed digest. *)
  | Moved of { resolved : string; committed : string }
  | Not_checked of { committed : string; error : string }  (** The tag could not be resolved. *)
  | Unreadable of string  (** The committed digest could not be read. *)

(* The digests compared, after '@': a repository spelled otherwise one day
   is not a moved base. *)
let digest r = match String.index_opt r '@' with Some i -> String.sub r (i + 1) (String.length r - i - 1) | None -> r

let freshness ~committed ~resolved =
  match (committed, resolved) with
  | Error e, _ -> Unreadable e
  | Ok c, Ok r when digest c = digest r -> Current_base c
  | Ok c, Ok r -> Moved { resolved = r; committed = c }
  | Ok c, Error e -> Not_checked { committed = c; error = e }

let describe ~tag = function
  | Current_base c -> Printf.sprintf "%s is current (%s)" tag c
  | Moved { resolved; committed } ->
      Printf.sprintf "%s now resolves to %s; the Containerfile has %s. A bump is a commit (see its comment)" tag
        resolved committed
  | Not_checked { committed; error } -> Printf.sprintf "could not check %s against %s: %s" tag committed error
  | Unreadable e -> Printf.sprintf "%s: its committed digest is unreadable: %s" tag e

let is_current = function Current_base _ -> true | _ -> false
