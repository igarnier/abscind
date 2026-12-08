(** Control's HTTP, whatever the route: the answers' form, who may ask, and
    what a request says. *)

(** {1 Answers} *)

val respond_json : ?status:Http.Status.t -> Yojson.Safe.t -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
val respond_error : Http.Status.t -> string -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** [{"error": message}]. *)

val no_content : unit -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]

(** {1 The sandbox a route is about} *)

val with_sandbox :
  _ Context.ctx -> Spec.Name.t -> (Sandbox.sandbox -> ([> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ] as 'a)) -> 'a
(** Its record, read now; else a 404, or a 500 if Podman cannot say. Takes no
    lock. *)

val with_running :
  _ Context.ctx -> Spec.Name.t -> (Sandbox.sandbox -> ([> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ] as 'a)) -> 'a
(** {!with_sandbox}, and {!not_running} if it does not run. *)

val respond_sandbox : _ Context.ctx -> Spec.Name.t -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** Its record, as the answer. *)

val conflict : reason:string -> string -> Sandbox.sandbox -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** 409: [{"error", "reason", "sandbox"}]. *)

val not_running : Sandbox.sandbox -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** The {!conflict} of a sandbox whose state does not allow the request. *)

(** {1 Who may ask} *)

val host_allowed : Http.Request.t -> bool
(** Its Host is a loopback name, so not a page's whose name was rebound to
    this address. *)

val authorized : _ Context.ctx -> Http.Request.t -> bool
(** It has control's token, compared in constant time. *)

val from_elsewhere : Http.Request.t -> bool
(** A browser says that it comes from another origin than control's own.
    Clients that send neither Sec-Fetch-Site nor Origin are not concerned.
    Only after {!host_allowed}, on which it relies. *)

(** {1 What it says} *)

val header : Http.Request.t -> string -> string option

val json_body : Http.Request.t -> bool
(** Declared as JSON. *)

val bundle_body : Http.Request.t -> bool
(** Declared as a git bundle, or as bytes. *)

val read_body : _ Eio.Flow.source -> string
(** At most 4 MiB, or it raises [Eio.Buf_read.Buffer_limit_exceeded]. *)

val query_flag : Uri.t -> string -> bool

val label_filters : Uri.t -> (string * string option) list
(** [?label=k=v] or [?label=k], repeated. *)

val matches : (string * string option) list -> (string * string) list -> bool
(** All the filters match the labels. *)
