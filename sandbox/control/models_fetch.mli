(** Asking an agent's API for its models, with control's credential. No
    error quotes a request, whose headers hold the credential. *)

val https_client : _ Eio.Net.t -> (Cohttp_eio.Client.t, string) result
(** A client for HTTPS, verifying hosts against the system's CAs. *)

val fetch_models :
  client:Cohttp_eio.Client.t -> clock:_ Eio.Time.clock -> Agent.t -> (Models.model list, string) result
(** All of the agent's list (at most 10 pages), within 15 s a page. An
    agent without [models_api], or without its credential in control, gets
    an error. *)
