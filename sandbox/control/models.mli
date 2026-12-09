(** An agent's models, as offered to clients (GET /v1/info, the session's
    config options): its aliases first, then what its API lists. *)

type model = {
  id : string;
  name : string;
  other_names : string list;
      (** Other names the agent runs this model under, never offered: only
          {!catalog_of_json} gives any. *)
  behind_plan : bool;
      (** A model the agent knows but would only upsell (a sandbox cannot
          get its plan): never offered ({!merge}) nor {!listed}, but its id
          and other names still count when the agent resolves a name. *)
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
    Vibe 3.1.5 keeps, by id, named by their label (their id if it is not
    printable), as vibe/core/config/layers/model_catalog.py keeps them: a
    provider that is absent, null or ["mistral"],
    [capabilities.function_calling], and no [requires] or one that Vibe
    knows ([{"kind": "higher_plan"}]: a model behind a plan, kept
    [behind_plan], since Vibe keeps it to upsell). Left out besides: an id as
    {!page_of_json} leaves out. Its [aliases] are its [other_names]
    (printable, not its id). *)

val merge : aliases:(string * string) list -> model list -> model list
(** The aliases (id, name), then the models whose id is none of theirs,
    leaving out those [behind_plan]. *)

val listed : aliases:(string * string) list -> model list -> string -> bool
(** Whether the agent runs a model of [aliases] (by id) or of the list
    under this name, as Vibe 3.1.5 resolves one
    (vibe/core/config/_model_aliases.py, build_alias_index, over every
    model it keeps, those behind a plan included): an id, or another name
    of exactly one model; and that model is not [behind_plan]. Another name
    that two models have names nothing; one that is an id names that model.
    Labels are never names. *)
