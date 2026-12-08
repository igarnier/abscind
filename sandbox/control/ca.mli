(** abscind's CA, for the egress proxy's TLS termination (egress stage b):
    the proxy signs with it, for the model API hosts only, the certificates
    it answers the sandboxes with. The certificate is constrained to those
    names. *)

val cert_file : string -> string
val key_file : string -> string
(** In the CA's directory: [ca.pem], which sandboxes get a copy of, and
    [ca.key], which no sandbox does. *)

val ensure : dir:string -> hosts:string list -> ([> `Created | `Kept ], string) result
(** Keeps the CA in [dir] if its key is the certificate's, it is constrained
    to exactly [hosts], and it has more than 90 days left; else makes
    another, for ten years. The key and the certificate are written one
    after the other, each whole or not at all: if only the first is, the
    next call makes both again. An error if [hosts] is empty: no permitted
    name would mean no constraint. *)

val permitted : X509.Certificate.t -> string list
(** The DNS names a certificate's constraints permit, sorted. *)

val rng : unit lazy_t
(** To force before anything that needs mirage-crypto's random numbers. *)

(** {1 A sandbox's copy}

    Each sandbox that gets the CA mounts a copy of its own, written just
    before its container starts, and never while it runs or is paused: the
    copy is what its agent trusts. *)

val copy : dir:string -> string -> (unit, string) result
(** [copy ~dir path]: the certificate in [dir], as the sandbox's, 0644.
    Nothing is written when it is that already; a failure leaves the one
    there is. *)

val read : string -> string option
(** A file's contents; [None] if it cannot be read. *)

val outdated : present:string -> copy:string option -> live:bool -> bool
(** Whether a sandbox trusts another CA than [present]: [copy] is its own,
    [None] when it has none, so does not use the CA. [live]: it runs or is
    paused; one that has exited gets the present one when it starts. *)
