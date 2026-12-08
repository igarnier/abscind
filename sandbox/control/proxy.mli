(** The egress proxy's container: kept running, its networks, its DNS server,
    and what it reports.

    What is remembered of Podman (its run root, the last failure to set the
    DNS server) is this module's alone. A proxy that runs is never stopped for
    an image that is refused or missing. *)

val ensure_proxy : _ Context.ctx -> (unit, [> `Image of string | `Down of string ]) result
(** The proxy runs, from its image. [`Image]: the image was refused or is
    missing, or the state directory could not be written, and a proxy that ran
    still runs. [`Down]: there is none. Raises {!Podman.Hung}: {!proxy_unfinished}
    then says whether a proxy that ran still does. Takes the proxy's lock. *)

val proxy_unfinished : _ Context.ctx -> bool
(** A start of the proxy is under way, or did not finish: the earlier one was
    to be removed, and the new one may run without its sandboxes' networks. The
    next {!ensure_proxy} starts it again. *)

val proxy_running : _ Context.ctx -> bool
(** From whatever image; not one of an unfinished start ({!proxy_unfinished}). *)

val connect_proxy : _ Context.ctx -> string -> (unit, string) result
(** Attaches that network to the proxy. *)

val attach_missing : _ Context.ctx -> unit
(** Attaches the proxy, which runs, to the network of each sandbox that it is
    not on: the start of a proxy passes over a network that it cannot attach
    (h8n7pxv7). One that cannot be attached now either has the problem
    "proxy-detached", cleared on each sandbox that is found or made attached.
    What Podman cannot say raises and clears nothing. A sandbox whose lock is
    held is left for the next call. Not under the proxy's lock, nor a sandbox's.

    Raises {!Podman.Hung}, the problem raised if it was the attaching that hung:
    the sandboxes after that one wait for a call without a hang. *)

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
