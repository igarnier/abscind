(** Tiny helpers for the [cohttp-eio] HTTP surface. *)

(** {1 Responses}

    Without CORS headers: browsers must not let other origins read them. *)

val respond_json : status:Http.Status.t -> Yojson.Safe.t -> Cohttp_eio.Server.response
val respond_error : status:Http.Status.t -> code:string -> message:string -> Cohttp_eio.Server.response
(** [{"error": {"code", "message"}}]. *)

val respond_empty : status:Http.Status.t -> Cohttp_eio.Server.response

(** {1 Requests} *)

val read_json : _ Eio.Flow.source -> (Yojson.Safe.t, string) result
(** A body of at most 1 MiB, read whole, without a deadline; an empty one is
    [{}]. Every failure but a cancellation is an [Error]. *)

val path : Http.Request.t -> string
val meth : Http.Request.t -> Http.Method.t

val split_path : string -> string list
(** The segments, without the empty ones; not decoded. *)

val query_param : Http.Request.t -> string -> string option

val query_int : Http.Request.t -> string -> int -> int
(** [query_int request key default]: the default also when it is no
    integer. *)

val header : Http.Request.t -> string -> string option

(** {1 The headers access is decided on}

    Read the same way by agentd and control (7x9tz96c). *)

val host_name : Http.Request.t -> string option
(** The host a request names, without its port, in lowercase: [[::1]:8787]
    gives [::1], [localhost:8787] gives [localhost]. *)

val bearer_token : Http.Request.t -> string option
(** The token of [Authorization: Bearer <token>], never empty. *)

val media_type : Http.Request.t -> string option
(** The content type without its parameters, in lowercase. *)
