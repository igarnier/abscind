(** Setting a sandbox aside, and taking it up again. Both take the sandbox's
    lock, and both can be repeated, also after {!Podman.Hung}, which both raise.
    That it was set aside on purpose is a file in its directory, which
    {!Sandbox} reads for the record. Of a sandbox whose creation did not finish,
    both answer 409 [creation_unfinished]. *)

val suspend_route : _ Context.ctx -> Uri.t -> Spec.Name.t -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** POST /v1/sandboxes/ID/suspend. *)

val resume_route : _ Context.ctx -> Spec.Name.t -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** POST /v1/sandboxes/ID/resume. A sandbox that was stopped reads [Exited],
    with its [suspended], until its agentd is ready: after a failure the record
    is as before. A container it started is then stopped again. If that fails or
    hangs, it is logged and the container may run: the record still reads
    [Exited] ({!Sandbox.starting}), and the next resume stops it, then starts
    it, while a suspend stops it. *)
