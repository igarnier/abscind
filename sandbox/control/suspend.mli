(** Setting a sandbox aside, and taking it up again. Both take the sandbox's
    lock, and both can be repeated. That it was set aside on purpose is a file
    in its directory, which {!Sandbox} reads for the record. *)

val suspend_route : _ Context.ctx -> Uri.t -> Spec.Name.t -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** POST /v1/sandboxes/ID/suspend. *)

val resume_route : _ Context.ctx -> Spec.Name.t -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** POST /v1/sandboxes/ID/resume. If it fails, the record's [suspended] is
    put back as it was (one that cannot be written is logged), and a container
    it started whose agentd isn't ready in time is stopped again (a stop that
    fails is logged: the container then runs). *)
