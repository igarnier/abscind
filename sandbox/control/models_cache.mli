(** The models each agent's API lists, asked by control with its own
    credential, and kept in memory.

    The two tables are this module's alone. A failed fetch keeps the last
    list, and no error quotes a request, whose headers hold the credential. *)

val https_client : _ Eio.Net.t -> (Cohttp_eio.Client.t, string) result
(** A client for HTTPS, verifying hosts against the system's CAs. *)

val refresh_models : client:Cohttp_eio.Client.t -> clock:_ Eio.Time.clock -> unit
(** Fetches the lists that are due: those not asked for yet; then, since the
    last try, after an hour for an agent with a list (also when that try
    failed, the list being kept), and five minutes for one without. *)

val models_for : Agent.t -> (Models.model list * string) option
(** What to offer for an agent, and where it is from: ["api"] or
    ["aliases"]. *)

val agents_json : image:(Agent.t -> (string * Yojson.Safe.t) list) -> Yojson.Safe.t
(** GET /v1/info's [agents], each with the fields of its [image]. *)
