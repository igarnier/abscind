(** The members of a JSON object. [None] when the value is not an object,
    has no such member, or has one of another type: nothing raises, as
    Yojson's own [Util] does. Of a repeated member, the first. *)

type json := Yojson.Safe.t

val member : string -> json -> json option
(** Of any type, [`Null] included. *)

val string_member : string -> json -> string option

val int_member : string -> json -> int option
(** Not a float, even a whole one. *)

val bool_member : string -> json -> bool option
val list_member : string -> json -> json list option

val assoc_member : string -> json -> json option
(** The member itself, if it is an object. *)
