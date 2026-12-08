(** The WebSocket to a relay-mode sandbox's agentd, through [podman exec]. *)

val attach_route :
  _ Context.ctx ->
  conn_sw:Eio.Switch.t ->
  Http.Request.t ->
  Uri.t ->
  Spec.Name.t ->
  [> `Expert of Http.Response.t * (Eio.Buf_read.t -> Eio.Buf_write.t -> 'a) | `Response of Cohttp_eio.Server.response Cohttp_eio.Server.IO.t ]
(** GET /v1/sandboxes/ID/attach. agentd's answer is read before the upgrade,
    so that its refusals are HTTP statuses. Afterwards the connection carries
    nothing else: the handler ends with [Websocket.Connection_done]. *)
