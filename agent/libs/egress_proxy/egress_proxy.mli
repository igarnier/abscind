(** The sandboxes' only way out (A4, egress stage (a)): an HTTPS proxy
    that accepts [CONNECT host:port] for the host names on the asking
    sandbox's list, and nothing else.

    It runs outside the sandboxes' network namespaces, in a container of its
    own on the sandboxes' internal networks (no route out) and on one with a
    route out. Each sandbox identifies itself with its own credential, in
    [Proxy-Authorization: Basic base64(NAME:TOKEN)] (an [HTTPS_PROXY] of
    the form [http://NAME:TOKEN@proxy:3128]). The proxy resolves names
    itself: sandboxes need no DNS. It decrypts nothing, except for the hosts
    a sandbox's [terminate] lists (egress stage b): there it is the TLS
    server, with certificates abscind's CA issues, and the TLS client of the
    real host.

    Every decision is logged, refusals included: the log is how the hosts an
    agent needs are found. *)

(** {1 Policy}

    Defined in {!Egress_policy}, shared with control, which writes it. *)

type pattern = Egress_policy.pattern

val pattern_of_string : string -> (pattern, string) result
val pattern_to_string : pattern -> string

type sandbox = Egress_policy.sandbox = {
  name : string;
  token : string;
  allow : pattern list;
  terminate : string list;
  credential : (string * string) option;
}

type policy = Egress_policy.policy = { sandboxes : sandbox list; deny_addresses : Eio.Net.Ipaddr.v4v6 list }

val policy_of_json : Yojson.Safe.t -> (policy, string) result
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
    unspecified ones. An IPv6 address that stands for an IPv4 one (mapped,
    compatible, NAT64 under 64:ff9b::/96, 6to4) is judged as that one; any
    other must be in 2000::/3, and not in 2001::/23 (IETF protocol
    assignments), 2001:db8::/32 or 3fff::/20 (documentation). *)

(** {1 TLS termination} *)

type ca = X509.Certificate.t * X509.Private_key.t

type termination
(** What the proxy terminates TLS with: abscind's CA, how it checks the
    real hosts, and the certificates it has issued. *)

val termination : ca:(unit -> (ca, string) result) -> upstream:X509.Authenticator.t -> termination
(** [ca] is called on each terminated connection (the CA may change: its
    certificates are reissued then); [upstream] verifies the real hosts'
    certificates (the public CAs, from ca-certs, in agentd). Installs
    mirage-crypto's default RNG. *)

val ca_of_files : cert:string -> key:string -> unit -> (ca, string) result
(** A [ca] reading the two PEM files, decoded again only when they change. *)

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
  ?head_timeout:float ->
  ?handshake_timeout:float ->
  ?on_refused:(string -> string -> int -> [ `Not_allowed | `Terminated_port ] -> unit) ->
  ?on_answer:(string -> meth:string -> path:string -> int -> string option -> unit) ->
  ?tls:termination ->
  [> [> `Generic ] Eio.Net.listening_socket_ty ] Eio.Resource.t ->
  'a
(** Serves proxy connections on the socket until cancelled. [policy] is
    called for each request (control rewrites it as sandboxes come and go).
    [address_ok] defaults to {!default_address_ok}, [resolve] (a
    name and a port to addresses) to [getaddrinfo]. A destination is tried
    address by address, 10 s each; when the name leads only to refused
    addresses, the answer is 403. The request head must arrive whole
    within [head_timeout] (10 s) and fit in 16 KiB and 200 headers (431).
    It is read as strictly as a terminated request's (400: a folded or
    malformed header, a control character, more than one
    Proxy-Authorization), HTTP/1.0 accepted too. At most [max_connections] at a time (1024), and
    [max_per_peer] per peer address (64; one internal network per sandbox
    makes it per sandbox), counted before authentication. A tunnel is
    closed after [idle] seconds (600) without a byte either way. Every
    wait on a peer is bounded, so that a stuck connection ends and gives
    back its slot: each read, and each 64 KiB piece of a write, within
    [idle] (a slow reader is not cut off, one that takes nothing is: the
    kernel wakes a blocked write once about a third of the send buffer is
    free, so the floor is a few KB/s at 600 s); each
    TLS handshake, the client's and the host's, whole within
    [handshake_timeout] (30 s). A peer that keeps a connection just alive,
    on purpose, holds it: it holds its own [max_per_peer] slots.
    [on_refused sandbox host port reason] is called for each destination
    refused with a 403, for whoever reports it (control, as a problem on the
    sandbox's record): [`Not_allowed], not on the sandbox's list;
    [`Terminated_port], a host in the sandbox's [terminate] on a port other
    than 443, which would be a plain tunnel to where any credential works.

    For a host in the sandbox's [terminate], on port 443: the proxy first
    connects to the host with TLS, verified with [tls]'s [upstream] (502
    if that fails, or without [tls]), then answers 200 and is the TLS
    server for the client, as the host (ALPN [http/1.1] only), with a
    certificate [tls]'s CA issued for that name. A client must wait for the
    200 before its handshake. Then it forwards HTTP/1.1 requests one after
    the other (keep-alive): [Authorization], [X-Api-Key],
    [Proxy-Authorization] and the credential's header are dropped, and so
    are those some front ends route on ([X-Forwarded-Host], [Forwarded],
    [X-Original-URL], [X-Rewrite-URL]); the sandbox's [credential] is set;
    bodies framed by Content-Length or chunked, a request's trailers
    dropped and an answer's passed on;
    answers passed back as they come (interim ones, chunked, sized or
    until close: server-sent events stream). Refused: other HTTP versions
    (505), upgrades, both framings or other codings, heads over 64 KiB
    or 200 headers (431), and a request's trailers over the same limits; an
    answer's trailers over them end the connection. Logged per request: method, path (no query),
    status. [on_answer sandbox ~meth ~path status retry_after] is called
    with each final answer to a request carrying the sandbox's credential
    (the request's method and path, without the query; the answer's
    Retry-After, if any), for whoever reports what the model API thinks of
    the credential (control, as problems). *)
