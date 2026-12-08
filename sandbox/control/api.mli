(** The routes. *)

val handle :
  _ Context.ctx ->
  conn_sw:Eio.Switch.t ->
  Http.Request.t ->
  _ Eio.Flow.source ->
  [> `Expert of Http.Response.t * (Eio.Buf_read.t -> Eio.Buf_write.t -> unit) | `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** Every request: Host first, then the page, which needs no token, then the
    token, the origin of a WebSocket, the body's type, and the route. A podman
    command that hung ({!Podman.Hung}) before the answer began is a 504 with the
    reason [podman_timeout]. *)
