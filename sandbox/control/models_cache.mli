(** The models each agent's API lists, kept in memory.

    One fetch at a time per agent: {!refresh} and {!check_model} share it,
    and it runs in a fiber of the switch given to {!make}, so that an asker
    that goes away leaves it to finish. A failed fetch keeps the last list. *)

type t

val make :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  fetch:(Agent.t -> (Models.model list, string) result) ->
  t
(** No list yet. [fetch] gets an agent's whole list (control's:
    {!Models_fetch.fetch_models}); its fibers run on [sw]. *)

val refresh : t -> unit
(** Fetches the lists that are due, one after another: those not asked for
    yet; then, since the last fetch started, after an hour for an agent with
    a list (also when that fetch failed, the list being kept), and five
    minutes for one without. *)

val check_model : t -> Agent.t -> string -> [ `Listed | `Unlisted of string list | `No_list ]
(** Whether the agent runs a model under this name ({!Models.listed}, over
    its aliases and its list). On a miss, the list is fetched again first,
    unless a fetch started less than a minute ago (a fetch in flight is
    waited for): this can take up to [fetch]'s own time. [`Unlisted]
    carries the ids it runs (aliases, then the list's). [`No_list]: control
    has no list for that agent (never got one, a first fetch in flight
    being waited for), so nothing is known. *)

val models_for : t -> Agent.t -> (Models.model list * string) option
(** What to offer for an agent, and where it is from: ["api"] or
    ["aliases"]. *)

val agents_json : t -> image:(Agent.t -> (string * Yojson.Safe.t) list) -> Yojson.Safe.t
(** GET /v1/info's [agents], each with the fields of its [image]. *)
