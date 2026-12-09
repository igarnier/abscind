(** An agent's models, as offered to clients (GET /v1/info, the session's
    config options): its aliases first, then what its API lists. *)

type model = {
  id : string;
  name : string;
  other_names : string list;
      (** Other names the agent runs this model under, never offered: only
          {!catalog_of_json} gives any. *)
}

val to_json : model -> Yojson.Safe.t

val page_of_json : Yojson.Safe.t -> (model list * string option, string) result
(** One page of an Anthropic-style model list ([data], [has_more],
    [last_id]): its models, and the id to continue after when there are
    more. A model is left out if its id is not 1 to 200 bytes without
    control characters; its name is its id if [display_name] is not. *)

val catalog_of_json : Yojson.Safe.t -> (model list, string) result
(** Mistral's model catalog for Vibe ([{"models": [{"id", "label",
    "aliases", "capabilities", "requires", "provider"}…]}]): the entries
    Vibe 3.1.5 can run, by id, named by their label (their id if it is
    not printable). Kept as Vibe keeps them: a provider that is absent, null
    or ["mistral"], and [capabilities.function_calling]. Left out besides:
    an entry with any [requires] (a model behind a plan, which Vibe would
    only upsell, and a sandbox cannot get), and an id as {!page_of_json}
    leaves out. Its [aliases] are its [other_names] (printable, not its
    id): Vibe runs the model under them too, but they are not offered. *)

val merge : aliases:(string * string) list -> model list -> model list
(** The aliases (id, name), then the models whose id is none of theirs. *)

val listed : aliases:(string * string) list -> model list -> string -> bool
(** Whether the agent runs a model of [aliases] (by id) or of the list
    under this name, as Vibe 3.1.5 resolves one: an id, or another name of
    exactly one model. Another name that two models have names nothing; one
    that is an id names that model. Labels are never names. *)
