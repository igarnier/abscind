(* What every part of control is given: the options, the clients of the
   outside (processes, HTTP), and the state that is shared. No interface: the
   record and its function are public. *)

type 'mgr ctx = {
  mgr : 'mgr Eio.Process.mgr;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  client : Cohttp_eio.Client.t;
  state_dir : string;
  images : (string * string) list;
      (** Agents' images given by option, by the agent's name; see {!agent_image}. *)
  proxy_image : string;  (** The egress proxy's own (yp755r7g). *)
  token : string;  (** Never logged. *)
  max_import : int;  (** Bytes: the largest bundle an import takes. *)
  max_export : int;  (** Bytes: the largest bundle an export gives. *)
  podman_deadline : float;
      (** Seconds: what a podman command may take that control waits for, the
          transfers' and agentd's own deadlines apart (6b3yvykd). *)
  transfer_deadline : float;
      (** Seconds: what an export or import may spend in the sandbox,
          under its lock (rypn4hjq). *)
  transfer_idle : float;
      (** Seconds: how long an upload may send nothing, or a download
          take no chunk, before its client is dropped (rypn4hjq). *)
  fs : Eio.Fs.dir_ty Eio.Path.t;
  injection : bool;
      (** Control keeps the credentials the proxy can set (egress stage b;
          on unless --no-egress-injection). *)
  locks : Locks.t;
      (** Per sandbox name: its mutex and how many fibers hold or await it. *)
  creating : (Spec.Name.t, unit) Hashtbl.t;  (** Names being created. *)
  models : Models_cache.t;  (** The agents' model lists. *)
  mutable podman_run_root : string option option;
      (** Podman's, once it was asked; [Some None]: rootful. Proxy's alone. *)
  mutable proxy_dns_not_set : string option;
      (** Why, as logged last; the same reason is not logged again. Proxy's alone. *)
}

(* The image a spec of that agent without one gets. *)
let agent_image ctx a = Agent.image ~set:ctx.images a

(* Serialises the operations on one sandbox (see [Locks.with_lock]: one
   domain only; across processes, the lock file taken at startup ensures
   there is one control per state directory).

   An operation that raises releases the lock, and the next one on the
   sandbox runs on what it left: a creation's exception is turned into its
   Error, whose cleanup deletes what it made (see put_sandbox); delete
   tolerates any state; suspend and resume act on the container's state as
   they find it; ensure_proxy starts from what runs. A start that did not
   finish, of a sandbox or of the proxy, left a file that says so
   (Sandbox.starting, Proxy.proxy_unfinished), so that none is taken for good. *)
let with_lock ctx (name : Spec.Name.t) f = Locks.with_lock ctx.locks (name :> string) f
