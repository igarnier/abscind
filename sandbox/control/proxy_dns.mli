(** The egress proxy's name resolving (esjw7m12): which DNS server its
    network out must name, and what a lookup in the proxy says. Decisions
    only; control does what they say.

    Why control names a server: without one, aardvark-dns (the DNS of
    Podman's networks) asks those of the resolv.conf Podman gave it, a mount
    that is lost when the host's /etc/resolv.conf is replaced, as
    NetworkManager does at boot. It then asks the host's own (127.0.0.53,
    say), which nothing answers in Podman's network namespace, from its next
    reload on: a sandbox's creation. A server named on the network does not
    depend on that file. *)

val forwarders : string -> (string list, string) result
(** The DNS forwarders in Podman's rootless-netns/info.json
    ([DnsForwardIps]): at least one, each an IP address, or an error. *)

val servers : string -> (string list, string) result
(** The DNS servers a network names, from [podman network inspect]'s output
    for that one network; [[]] for none. *)

type outcome =
  | Unchanged  (** The network names the forwarders, and nothing else. *)
  | Set of { now : string list; before : string list }
  | Not_set of string  (** Why; the network is as it was. *)

val ensure :
  forwarders:(unit -> (string list, string) result) ->
  servers:(unit -> (string list, string) result) ->
  update:(string list -> (unit, string) result) ->
  outcome
(** Makes the network's servers the forwarders, and nothing else: the
    network is control's own. [update] gets the arguments of [podman network
    update], without the network. Forwarders or servers that cannot be read
    change nothing. *)

type lookup =
  | Resolves
  | Fails
  | Unknown of string  (** The lookup did not run: it says nothing of the DNS. *)

val lookup_command : string -> string list
(** The command that looks a host up in the proxy's container, through
    getaddrinfo as the proxy does, for 5 s at most. *)

val lookup_of : (string, string) result -> lookup
(** What its output says, or the error of running it. *)

type state
(** The failed lookups in a row, and whether the last was the first. *)

val initial : state

type action =
  | Nothing
  | Report of { first : bool }  (** The second failure in a row, or a later one. *)
  | Clear of { reported : bool }  (** It resolves; [reported], it did not before. *)

val step : state -> lookup -> state * action

val confirm_soon : state -> bool
(** The last lookup was a first failure: look again soon, once. *)
