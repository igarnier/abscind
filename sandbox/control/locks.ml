(* One lock per name, for control's operations on a sandbox (see
   [Context.with_lock]). *)

type t = (string, Eio.Mutex.t * int ref) Hashtbl.t

let create () : t = Hashtbl.create 16

(* Runs [f] holding [name]'s lock. The tables are plain Hashtbls: this
   relies on running on a single domain, where fibers only switch at
   effects, so the lookups and updates below cannot interleave. An entry
   lives only while some fiber holds or awaits it.

   [f] runs protected from cancellation, so that an operation is not cut
   midway. If it raises, the lock is released, not poisoned (use_ro): the
   next operation on the name runs. The callers make that safe (see
   Context.with_lock).

   Protected on purpose, unlike control's writes to peers (yayq552c): what
   runs here is control's own podman operations on one sandbox (create,
   delete, start, the proxy), which, cut midway, could leave it half made.
   No peer can stall them, and each podman command has a limit (Podman,
   6b3yvykd). What is left: one that waits in the kernel (state D) cannot be
   killed, and holds the lock until it ends. *)
let with_lock (t : t) name f =
  let m, users =
    match Hashtbl.find_opt t name with
    | Some entry -> entry
    | None ->
        let entry = (Eio.Mutex.create (), ref 0) in
        Hashtbl.replace t name entry;
        entry
  in
  incr users;
  Fun.protect
    ~finally:(fun () ->
      decr users;
      if !users = 0 then Hashtbl.remove t name)
    (fun () -> Eio.Mutex.use_ro m (fun () -> Eio.Cancel.protect f))

(* No fiber switches between the look and the taking: an entry is there if and
   only if some fiber holds or awaits the lock. *)
let try_with_lock t name f = if Hashtbl.mem t name then None else Some (with_lock t name f)

(* For tests: the names with an entry. *)
let held (t : t) = Hashtbl.fold (fun name _ acc -> name :: acc) t [] |> List.sort compare
