(** The models each agent's API lists, asked by control with its own
    credential, and kept in memory.

    The two tables are this module's alone. A failed fetch keeps the last
    list, and no error quotes a request, whose headers hold the credential. *)

val https_client : _ Eio.Net.t -> (Cohttp_eio.Client.t, string) result
(** A client for HTTPS, verifying hosts against the system's CAs. *)

val refresh_models : client:Cohttp_eio.Client.t -> clock:_ Eio.Time.clock -> unit
(** Fetches the lists that are due: an hour after a success, five minutes
    after a failure. *)

val models_for : Agent.t -> (Models.model list * string) option
(** What to offer for an agent, and where it is from: ["api"] or
    ["aliases"]. *)

val agents_json : unit -> Yojson.Safe.t
(** GET /v1/info's [agents]. *)
