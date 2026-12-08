(** Code in and out of a sandbox, by git: export, import, and the state of its
    repository.

    An export and an import are one at a time per sandbox. The client's part
    (its upload, its download) is done without the sandbox's lock, on a file
    of control's, so that a slow client never holds it. The sandbox's part is
    done under the lock, by one deadline that control keeps; then, still under
    the lock, the bundle in the sandbox is removed, within 10 s of its own.
    {!git_route} is apart: no lock, and a deadline of the same length. *)

val export_route :
  _ Context.ctx ->
  conn_sw:Eio.Switch.t ->
  Uri.t ->
  Spec.Name.t ->
  [> `Expert of Http.Response.t * (Eio.Buf_read.t -> Eio.Buf_write.t -> unit) | `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** GET /v1/sandboxes/ID/export. *)

val import_route : _ Context.ctx -> Uri.t -> Spec.Name.t -> _ Eio.Flow.source -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** PUT /v1/sandboxes/ID/import, the bundle in the body. *)

val prune_route : _ Context.ctx -> Uri.t -> Spec.Name.t -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** DELETE /v1/sandboxes/ID/upstream: under the lock, by a deadline of the
    same length. *)

val git_route : _ Context.ctx -> Spec.Name.t -> [> `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** GET /v1/sandboxes/ID/git: without the lock, its git commands by one
    deadline (504 [sandbox_timeout] past it) and with [--no-optional-locks]:
    [git status] doesn't refresh the repository's index, nor take its
    [index.lock]. *)
