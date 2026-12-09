(* See cgroup.mli. *)

let root = "/sys/fs/cgroup"

(* Only for Unix_error and Sys_error, the handlers' two. *)
let error what path = function
  | Unix.Unix_error (e, _, _) -> Error (Printf.sprintf "%s %s: %s" what path (Unix.error_message e))
  | Sys_error e -> Error (Printf.sprintf "%s %s: %s" what path e)
  | e -> raise e

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | s -> Ok s
  | exception ((Unix.Unix_error _ | Sys_error _) as e) -> error "reading" path e

(* One write: the cgroup files take short texts (a byte or a number)
   whole, so the count is not checked. *)
let write path text =
  match
    let fd = Unix.openfile path [ Unix.O_WRONLY ] 0 in
    Fun.protect
      ~finally:(fun () -> Unix.close fd)
      (fun () -> ignore (Unix.write_substring fd text 0 (String.length text)))
  with
  | () -> Ok ()
  | exception ((Unix.Unix_error _ | Sys_error _) as e) -> error "writing" path e

let available ?self_cgroup dir =
  let own = match self_cgroup with Some s -> Ok s | None -> read "/proc/self/cgroup" in
  match own with
  | Error e -> Error e
  | Ok s when String.trim s <> "0::/" -> Error ("not at the root of a cgroup namespace (" ^ String.trim s ^ ")")
  | Ok _ -> (
      match Unix.access dir [ Unix.W_OK ] with
      | () -> Ok ()
      | exception ((Unix.Unix_error _ | Sys_error _) as e) -> error "writing to" dir e)

let make dir =
  (* chmod: mkdir's mode goes through the umask. *)
  match
    Unix.mkdir dir 0o755;
    Unix.chmod dir 0o755
  with
  | () -> Ok ()
  | exception Unix.Unix_error (Unix.EEXIST, _, _) -> Error `Exists
  | exception ((Unix.Unix_error _ | Sys_error _) as e) -> Result.map_error (fun e -> `Failed e) (error "making" dir e)

let file dir name = Filename.concat dir name
let enter dir = write (file dir "cgroup.procs") "0"
let kill dir = write (file dir "cgroup.kill") "1"

let populated dir =
  match read (file dir "cgroup.events") with
  | Error e -> Error e
  | Ok s -> (
      match
        List.find_map
          (fun line -> match String.split_on_char ' ' (String.trim line) with [ "populated"; v ] -> Some v | _ -> None)
          (String.split_on_char '\n' s)
      with
      | Some "0" -> Ok false
      | Some "1" -> Ok true
      | _ -> Error ("no populated line in " ^ file dir "cgroup.events"))

let wait_empty ~sleep ~timeout dir =
  let rec go left =
    match populated dir with
    | Ok false -> true
    | Error _ -> false
    | Ok true when left <= 0. -> false
    | Ok true ->
        sleep 0.02;
        go (left -. 0.02)
  in
  go timeout

let remove dir =
  match Unix.rmdir dir with
  | () -> Ok ()
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Ok ()
  | exception ((Unix.Unix_error _ | Sys_error _) as e) -> error "removing" dir e

let children dir =
  match Sys.readdir dir with
  | names ->
      Ok
        (Array.to_list names |> List.sort compare
        |> List.map (file dir)
        |> List.filter (fun p -> try Sys.is_directory p with Sys_error _ -> false))
  | exception ((Unix.Unix_error _ | Sys_error _) as e) -> error "reading" dir e

(* u+rwx on a directory of our own, so that it can be read and emptied;
   another's is left as it is. *)
let own_rwx d =
  match Unix.stat d with
  | st when st.Unix.st_uid = Unix.geteuid () && st.st_perm land 0o700 <> 0o700 -> (
      match Unix.chmod d (st.st_perm lor 0o700) with
      | () -> Ok ()
      | exception ((Unix.Unix_error _ | Sys_error _) as e) -> error "making it ours to empty:" d e)
  | _ -> Ok ()
  | exception ((Unix.Unix_error _ | Sys_error _) as e) -> error "reading" d e

let clean_below dir =
  let failures = ref [] in
  let note = function Ok () -> () | Error e -> failures := e :: !failures in
  let rec clean d =
    note (own_rwx d);
    (match children d with Ok cs -> List.iter clean cs | Error e -> note (Error e));
    note (remove d)
  in
  (match children dir with Ok cs -> List.iter clean cs | Error e -> note (Error e));
  match List.rev !failures with [] -> Ok () | l -> Error l

let limit dir ~descendants ~depth =
  Result.bind
    (write (file dir "cgroup.max.descendants") (string_of_int descendants))
    (fun () -> write (file dir "cgroup.max.depth") (string_of_int depth))

let grant ~gid paths =
  List.fold_left
    (fun acc p ->
      Result.bind acc (fun () ->
          match
            Unix.chown p (-1) gid;
            let mode = (Unix.stat p).Unix.st_perm in
            Unix.chmod p (mode lor 0o020)
          with
          | () -> Ok ()
          | exception ((Unix.Unix_error _ | Sys_error _) as e) -> error "granting" p e))
    (Ok ()) paths
