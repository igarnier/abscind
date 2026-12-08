(** The images: the sandboxes' and the egress proxy's, checked before they
    are used, and listed for the API.

    An image is used only if it speaks the same interface as this control
    ({!Protocol}): the agent's and the proxy's numbers are apart, so that a
    change of one does not refuse the other. *)

val image_id : _ Context.ctx -> string -> (string, string) result
val image_exists : _ Context.ctx -> string -> bool

val image_protocol : _ Context.ctx -> string -> string option
(** The interface its agentd speaks, if its label says. *)

val proxy_image_protocol : _ Context.ctx -> string option
(** The one the proxy's image speaks. *)

val check_image : _ Context.ctx -> string -> (unit, string) result
(** An agent's image; the error says what to rebuild. *)

val check_image_agent : _ Context.ctx -> string -> Agent.t -> (unit, string) result
(** Whether the image has the agent, by its label ({!Agent.in_image}); the error
    says which it has. *)

val check_proxy_image : _ Context.ctx -> (unit, string) result
(** Control's own, [ctx.proxy_image]. *)

val list_images : _ Context.ctx -> (Yojson.Safe.t list, string) result
(** Those a sandbox can start from, by digest, with the agents each has
    ([null] if its label does not say); never the proxy's. *)
