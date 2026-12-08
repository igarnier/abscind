(* What every part of control is given: the options, the clients of the
   outside (processes, HTTP), and the state that is shared. No interface: the
   record and its two functions are all public. *)

type 'mgr ctx = {
  mgr : 'mgr Eio.Process.mgr;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  client : Cohttp_eio.Client.t;
  state_dir : string;
  image : string;
  proxy_image : string;  (** The egress proxy's own (yp755r7g). *)
  token : string;  (** Never logged. *)
  max_import : int;  (** Bytes: the largest bundle an import takes. *)
  max_export : int;  (** Bytes: the largest bundle an export gives. *)
  transfer_deadline : float;
      (** Seconds: what an export or import may spend in the sandbox,
          under its lock (rypn4hjq). *)
  transfer_idle : float;
      (** Seconds: how long an upload may send nothing, or a download
          take no chunk, before its client is dropped (rypn4hjq). *)
  transfers : (string, unit) Hashtbl.t;
      (** Sandboxes with an export or import under way: one at a time. *)
  fs : Eio.Fs.dir_ty Eio.Path.t;
  injection : bool;
      (** Control keeps the credentials the proxy can set (egress stage b;
          on unless --no-egress-injection). *)
  locks : Locks.t;
      (** Per sandbox name: its mutex and how many fibers hold or await it. *)
  creating : (string, unit) Hashtbl.t;  (** Names being created. *)
  watchers : (int, string -> string -> unit) Hashtbl.t;
      (** The event streams, told of the changes Podman has no event for:
          the event's name, then the sandbox's. *)
  next_watcher : int ref;
}

(* A change of a sandbox that only control knows of: its creation's end
   ("creating" is ours, not Podman's), an "update"; a problem appearing or
   disappearing, "problems". *)
let changed ?(event = "update") ctx name = Hashtbl.iter (fun _ f -> f event name) ctx.watchers

(* Serialises the operations on one sandbox (see [Locks.with_lock]: one
   domain only; across processes, the lock file taken at startup ensures
   there is one control per state directory).

   An operation that raises releases the lock, and the next one on the
   sandbox runs on what it left: a creation's exception is turned into its
   Error, whose cleanup deletes what it made (see put_sandbox); delete
   tolerates any state; suspend and resume act on the container's state as
   they find it; ensure_proxy starts from what runs. *)
let with_lock ctx name f = Locks.with_lock ctx.locks name f
