(** The egress proxy's policy, shared by the proxy (agent/libs/egress_proxy)
    and control (sandbox/control), which writes it: one definition of its
    types, of the host patterns of an allow list, and of its JSON (Q3). *)

type pattern
(** An allowed destination: ["host"], ["host:port"], ["*.domain"] (its
    subdomains, not the domain itself) or ["*.domain:port"]. The port is 443
    when not given. Host names only: no IP addresses. *)

val pattern_of_string : string -> (pattern, string) result
val pattern_to_string : pattern -> string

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
(** [{"sandboxes": [{"name": N, "token": T, "allow": [P, ...],
    "terminate": [H, ...], "credential": {"header": K, "value": V}}, ...],
    "denyAddresses": [IP, ...]}], [terminate], [credential] and
    [denyAddresses] optional; names are unique; [V] has no control
    characters. *)

val policy_to_json : policy -> Yojson.Safe.t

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
