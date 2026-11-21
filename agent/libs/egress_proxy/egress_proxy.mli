(** The sandboxes' only way out (A4, egress stage (a)): an HTTPS proxy
    that accepts [CONNECT host:port] for the host names on the asking
    sandbox's list, and nothing else.

    It runs outside the sandboxes' network namespaces, in a container of its
    own on the sandboxes' internal networks (no route out) and on one with a
    route out. Each sandbox identifies itself with its own credential, in
    [Proxy-Authorization: Basic base64(NAME:TOKEN)] (an [HTTPS_PROXY] of
    the form [http://NAME:TOKEN@proxy:3128]). The proxy resolves names
    itself: sandboxes need no DNS. It does not decrypt anything.

    Every decision is logged, refusals included: the log is how the hosts an
    agent needs are found. *)

(** {1 Policy} *)

type pattern
(** An allowed destination: ["host"], ["host:port"], ["*.domain"] (its
    subdomains, not the domain itself) or ["*.domain:port"]. The port is 443
    when not given. Host names only: no IP addresses. *)

val pattern_of_string : string -> (pattern, string) result
val pattern_to_string : pattern -> string

type sandbox = { name : string; token : string; allow : pattern list }
type policy = {
  sandboxes : sandbox list;
  deny_addresses : Eio.Net.Ipaddr.v4v6 list;
      (** Refused whatever their class: the addresses of the machine the
          proxy runs on, which control knows and the proxy, in its
          container, does not. *)
}

val policy_of_json : Yojson.Safe.t -> (policy, string) result
(** [{"sandboxes": [{"name": N, "token": T, "allow": [P, ...]}, ...],
    "denyAddresses": [IP, ...]}], [denyAddresses] optional; names are
    unique. *)

val policy_to_json : policy -> Yojson.Safe.t

type refusal =
  | Unauthenticated  (** No credential, or not one of the policy's. *)
  | Bad_target of string  (** Not a [host:port] the proxy can match. *)
  | Not_allowed of string * string * int
      (** Sandbox, host and port: not on the sandbox's list. *)

val decide :
  policy -> authorization:string option -> target:string ->
  (string * string * int, refusal) result
(** [decide policy ~authorization ~target]: the [Proxy-Authorization]
    header's value and the [CONNECT] request's target; [Ok (sandbox, host,
    port)] when allowed, the host lowercased and without a final dot. *)

val default_address_ok : Eio.Net.Ipaddr.v4v6 -> bool
(** Whether an allowed name may lead to this address: public addresses
    only, so not loopback, link-local (cloud metadata), private, shared
    (100.64/10), reserved, documentation, benchmarking, multicast or
    unspecified ones, in IPv4 or IPv6. An IPv6 address that stands for an
    IPv4 one (mapped, compatible, NAT64, 6to4) is judged as that one. *)

(** {1 Serving} *)

val serve :
  net:_ Eio.Net.t ->
  clock:_ Eio.Time.clock ->
  policy:(unit -> policy) ->
  ?address_ok:(Eio.Net.Ipaddr.v4v6 -> bool) ->
  ?resolve:(string -> int -> Eio.Net.Sockaddr.stream list) ->
  ?max_connections:int ->
  ?max_per_peer:int ->
  ?idle:float ->
  ?on_refused:(string -> string -> int -> unit) ->
  [> [> `Generic ] Eio.Net.listening_socket_ty ] Eio.Resource.t ->
  'a
(** Serves proxy connections on the socket until cancelled. [policy] is
    called for each request (control rewrites it as sandboxes come and go).
    [address_ok] defaults to {!default_address_ok}, [resolve] (a
    name and a port to addresses) to [getaddrinfo]. A destination is tried
    address by address, 10 s each; when the name leads only to refused
    addresses, the answer is 403. The request head must arrive within 10 s
    and fit in 16 KiB. At most [max_connections] at a time (1024), and
    [max_per_peer] per peer address (64; one internal network per sandbox
    makes it per sandbox), counted before authentication. A tunnel is
    closed after [idle] seconds (600) without a byte either way.
    [on_refused sandbox host port] is called for each destination refused
    as not on the sandbox's list (a 403 "not allowed"), for whoever reports
    it (control, as a problem on the sandbox's record). *)
