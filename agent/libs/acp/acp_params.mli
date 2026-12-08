(** Reading a request's params, for both roles ([Acp_client], [Acp_agent]):
    anything wrong with them is [Invalid_params]. *)

val ( let* ) : ('a, 'e) result -> ('a -> ('b, 'e) result) -> ('b, 'e) result

val invalid_params : ('a, string) result -> ('a, Jsonrpc.Error.t) result

val required :
  string -> (string -> Yojson.Safe.t -> 'a option) -> string -> Yojson.Safe.t -> ('a, Jsonrpc.Error.t) result
(** [required name decode method_ params]: the member [name], read by
    [decode] (one of {!Acp}'s [_member]s); the error names [method_]. *)

val strings_of_json : Yojson.Safe.t -> (string list, string) result
(** An array of strings. *)
