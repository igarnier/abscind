(** Sandbox specifications: what a client asks for in PUT /v1/sandboxes/KEY,
    checked before any of it reaches a podman command line. Only {!of_json}
    makes one. *)

type secret_mode = Env | File

(** A secret's value is given in the spec, or is one that control holds
   ([{"from": "control"}], see Credentials), for credentials the client
   should not hold. *)
type source = Value of string | From_control

type secret = private { source : source; mode : secret_mode }

(** How a host talks to the agent: agentd's HTTP API (the web page), or
   relay mode, where the host is the ACP client, attached through the
   control plane (GET /v1/sandboxes/ID/attach). *)
type mode = Http | Relay

val mode_text : mode -> string
val mode_of_text : string -> mode option
(** ["http"] or ["relay"]: in the API, and as the container's label. *)

type t = private {
  image : string option;  (** Default: the control plane's image. *)
  agent : string;  (** One of {!Agent.names}. *)
  mode : mode;  (** Default: [Http]. *)
  labels : (string * string) list;  (** The client's own, sorted by key. *)
  env : (string * string) list;  (** Sorted by name. *)
  secrets : (string * secret) list;  (** Sorted by name. *)
  memory : string;  (** Podman's syntax: digits and an optional unit. *)
  cpus : float option;
  pids : int;
  max_lifetime : int option;  (** Seconds. *)
  model : string option;
      (** The model the agent starts with (the agent resolves it; a session
          may change it). *)
  egress_require : bool;
      (** [egress.require: "allowlist"]: refuse to create the sandbox unless
          its egress would be "allowlist" (see Egress). *)
  egress_allow : Egress_policy.pattern list;
      (** Hosts the sandbox may reach through the egress proxy, besides its
          agent's own, as the proxy reads them; in the order of
          their text, without duplicates. Their text: {!egress_allow_text}. *)
}

val of_json : Yojson.Safe.t -> (t, string) result
(** The error is a sentence for the client, and holds no secret's value. *)

val valid_image : string -> bool
(** An image reference ([name[:tag][@digest]]) or id, safe on a command line. *)

val fingerprint : t -> string
(** 32 hex digits, of the spec as sent but for the secrets' values: tells a
    repeated PUT from a conflicting one. An absent image stays absent, and a
    field added later counts only when it is set, so that older sandboxes
    keep theirs. *)

val egress_allow_text : t -> string list
(** The patterns' normalized text: what the fingerprint, the label, the
    record and the proxy's policy hold. *)

val proxy_vars : string list
(** The variables control sets for the egress proxy, which a spec cannot. *)

(** {1 Names} *)

(** A sandbox's name: its container's, and the prefix of everything it owns
    (secrets, network, volumes, its directory in control's state). Exactly
    ["abscind-"] and 16 lowercase hex digits, so that nothing else's name is
    one, and the prefix ["NAME-"] matches only its own objects. *)
module Name : sig
  type t = private string

  val of_key : string -> t
  (** The same for the same key: creation is idempotent. *)

  val of_string : string -> t option
end

val is_sandbox_name : string -> bool

(** {1 Texts} *)

val valid_key : string -> bool
(** A client's key: 1 to 256 bytes of UTF-8, no ASCII control character. *)

val reserved_label : string -> bool
(** One of control's own ([abscind.]), which a spec cannot set. *)

val parse_duration : string -> int option
(** ISO 8601, the subset P[nD][T[nH][nM][nS]], in seconds. *)

val is_alnum : char -> bool
(** ASCII letters and digits. *)

val hex_digest : string -> string
(** BLAKE2b-256, in lowercase hex. *)
