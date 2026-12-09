(** An agent's models, as offered to clients (GET /v1/info, the session's
    config options): its aliases first, then what its API lists. *)

type model = { id : string; name : string }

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
    leaves out. Aliases are not offered: each is the same model as its
    id. *)

val merge : aliases:(string * string) list -> model list -> model list
(** The aliases (id, name), then the models whose id is none of theirs. *)
