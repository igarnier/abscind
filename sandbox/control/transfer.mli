(** Code in and out of a sandbox, by git: export, import, and the state of its
    repository.

    An export and an import are one at a time per sandbox. The client's part
    (its upload, its download) is done without the sandbox's lock, on a file
    of control's; the sandbox's part under it, by one deadline that control
    keeps, so that neither a slow client nor a stuck git holds the lock. *)

val export_route :
  _ Context.ctx ->
  conn_sw:Eio.Switch.t ->
  Uri.t ->
  string ->
  [> `Expert of Http.Response.t * (Eio.Buf_read.t -> Eio.Buf_write.t -> unit) | `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** GET /v1/sandboxes/ID/export. *)

val import_route : _ Context.ctx -> Uri.t -> string -> _ Eio.Flow.source -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** PUT /v1/sandboxes/ID/import, the bundle in the body. *)

val prune_route : _ Context.ctx -> Uri.t -> string -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** DELETE /v1/sandboxes/ID/upstream: under the lock and the same deadline. *)

val git_route : _ Context.ctx -> string -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** GET /v1/sandboxes/ID/git: reads only, without the lock. *)
