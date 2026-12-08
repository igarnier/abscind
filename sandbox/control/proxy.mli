(** The egress proxy's container: kept running, its networks, its DNS server,
    and what it reports.

    What is remembered of Podman (its run root, the last failure to set the
    DNS server) is this module's alone. A proxy that runs is never stopped for
    an image that is refused or missing. *)

val ensure_proxy : _ Context.ctx -> (unit, [> `Image of string | `Down of string ]) result
(** The proxy runs, from its image. [`Image]: the image was refused or is
    missing, and a proxy that ran still runs. [`Down]: there is none. Under
    the proxy's lock. *)

val proxy_running : _ Context.ctx -> bool
(** From whatever image. *)

val connect_proxy : _ Context.ctx -> string -> (unit, string) result
(** Attaches that network to the proxy. *)

val remove_network : _ Context.ctx -> Spec.Name.t -> unit
(** The sandbox's, detached from the proxy first, which would go with it. *)

val proxy_dns_host : string
(** The host {!proxy_lookup} resolves. *)

val proxy_lookup : _ Context.ctx -> Proxy_dns.lookup
(** Whether the proxy resolves names; at most 10 s. *)

val check_sandbox_ca : _ Context.ctx -> present:string -> state:Sandbox.state -> Spec.Name.t -> bool
(** Raises or clears "ca-replaced" on the sandbox; whether it is raised. *)

val check_sandboxes_ca : _ Context.ctx -> (Spec.Name.t list, string) result
(** The same on every sandbox: those that trust another CA. *)

val proxy_fact : _ Context.ctx -> string -> unit
(** One line of the proxy's output: a fact, which becomes a problem or clears
    one, or anything else, ignored. *)
