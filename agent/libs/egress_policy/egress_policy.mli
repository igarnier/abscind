(** The egress proxy's policy, shared by the proxy (agent/libs/egress_proxy)
    and control (sandbox/control), which writes it: one definition of its
    types, of the host patterns of an allow list, and of its JSON (Q3). *)

type pattern
(** An allowed destination: ["host"], ["host:port"], ["*.domain"] (its
    subdomains, not the domain itself) or ["*.domain:port"]. The port is 443
    when not given. Host names only: no IP addresses. *)

val pattern_of_string : string -> (pattern, string) result
val pattern_to_string : pattern -> string
(** Normalized: lowercase, without a final dot, the port only if it is not
    443. [pattern_of_string] reads it back as the same pattern. *)

val pattern_port : pattern -> int

type sandbox = {
  name : string;
  token : string;
  allow : pattern list;
  terminate : string list;
      (** Hosts (on port 443, and also in [allow]) whose TLS the proxy
          terminates: names, normalized like patterns, no wildcards. *)
  credential : (string * string) option;
      (** The header (a lowercase name) and value the proxy sets on the
          requests to those hosts, the sandbox's own credential headers
          dropped. A secret: never logged, never in an error. *)
}
type policy = {
  sandboxes : sandbox list;
  deny_addresses : Eio.Net.Ipaddr.v4v6 list;
      (** Refused whatever their class: the addresses of the machine the
          proxy runs on, which control knows and the proxy, in its
          container, does not. *)
}

val policy_of_json : Yojson.Safe.t -> (policy, string) result
(** All or nothing: an [Error] if {!read_policy} would drop anything, or the
    file's version is newer than {!format_version}. *)
(** [{"sandboxes": [{"name": N, "token": T, "allow": [P, ...],
    "terminate": [H, ...], "credential": {"header": K, "value": V}}, ...],
    "denyAddresses": [IP, ...]}], [terminate], [credential] and
    [denyAddresses] optional; names are unique; [V] has no control
    characters. *)

val policy_to_json : policy -> Yojson.Safe.t
(** Written with ["version": format_version]. *)

val format_version : int
(** The policy's format, written by {!policy_to_json} and the newest
    {!read_policy} understands. *)

type dropped = { entry : string option;  (** Its name, when readable. *) reason : string }
(** A sandbox's entry left out of the policy read. A reason never quotes a
    credential. *)

type read = {
  policy : policy;
  dropped : dropped list;
  version : int;  (** The file's: newer than {!format_version}, say so. *)
}

val read_policy : Yojson.Safe.t -> (read, string) result
(** The proxy's reader, which degrades per sandbox: an entry it cannot read,
    or whose own ["version"] is newer than {!format_version}, is dropped
    (that sandbox is then denied everything) and the rest applies; so are
    all the entries of a name given twice. Unknown fields are ignored.
    Whole-policy errors ([Error]: the reader keeps its previous policy):
    not an object, no [sandboxes] list, a bad [version], and any bad
    [denyAddresses] entry, which is not safe to drop (an address meant to
    be refused would be allowed). So a field a newer control adds to
    restrict a sandbox must come with the entry's ["version"] raised, and an
    older proxy drops that entry rather than ignoring the field. *)

val normalize_name : string -> string option
(** A DNS name, lowercased, without a final dot: labels of letters, digits,
    hyphens and underscores, at least two, the last neither all digits nor
    hexadecimal ("0x7f"); [None] otherwise. *)

val matches : pattern -> string -> int -> bool
(** [matches p host port]: [host] (normalized) and [port] are allowed by
    [p]. *)

val split_port : string -> (string * int option, string) result
(** ["host:port"] into the host and the port, if any (1 to 65535, at most
    5 digits); an [Error] for a bad port. *)
