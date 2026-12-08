(** Parser and mapper for the Claude Code [--output-format stream-json] stream.

    The stream-json shape is not a public, versioned contract. It is isolated
    here so the adapter can be pinned to a known CLI version. *)

type content =
  | Text of string
  | Thinking of string
  | Tool_use of { id : string; name : string; input : Yojson.Safe.t }
  | Tool_result of { tool_use_id : string; content : string; is_error : bool }
  | Other of Yojson.Safe.t

type event =
  | System_init of { session_id : string option; raw : Yojson.Safe.t }
  | Assistant of {
      session_id : string option;
      content : content list;
      raw : Yojson.Safe.t;
    }
  | User of {
      session_id : string option;
      content : content list;
      raw : Yojson.Safe.t;
    }
  | Result of {
      session_id : string option;
      subtype : string;
      is_error : bool;
      result : string option;
      total_cost_usd : float option;
      usage : Yojson.Safe.t option;
      raw : Yojson.Safe.t;
    }
  | Rate_limit of Yojson.Safe.t
  | Permission_request of {
      request_id : string;
      tool_name : string;
      input : Yojson.Safe.t;
      tool_use_id : string option;
      suggestions : Yojson.Safe.t list;
          (** [permission_suggestions]: permission updates (rules to add,
             mostly) that would stop Claude asking again, to send back with
             an "always allow" answer. *)
      suppress_always : bool;
          (** [suppress_always_allow_rule]: no "always allow" may be offered
             for this prompt. *)
    }
      (** A [control_request] with subtype [can_use_tool]: Claude asks the
         host whether a tool may run, and waits for a [control_response]
         (see [permission_response]). *)
  | Control_cancel of { request_id : string }
      (** Claude no longer waits for the answer to [request_id]. *)
  | Unknown of Yojson.Safe.t

val of_json : Yojson.Safe.t -> event
(** [Unknown] for what is not one of the others, or lacks a field they need. *)

val content_list : Yojson.Safe.t option -> content list
(** A message's [content]; empty if it is not a list. *)

(** {1 What the host sends} *)

val user_message : string -> Yojson.Safe.t

val permission_response :
  request_id:string ->
  [< `Allow of Yojson.Safe.t | `Allow_always of Yojson.Safe.t * Yojson.Safe.t list | `Deny of string ] ->
  Yojson.Safe.t
(** The answer to a [Permission_request]: run the tool with that input
    (possibly changed), also with permission updates so that Claude does not
    ask again, or refuse with a message Claude gets to see. *)

val interrupt_request : request_id:string -> Yojson.Safe.t
(** Asks Claude to stop the running turn, as the Agent SDK's [interrupt]
    does. Claude answers with a [control_response] carrying [request_id],
    then ends the turn with a [result]. *)

(** {1 In ACP's terms} *)

val tool_kind : string -> string
(** ACP's kind of a tool of Claude's, by its name; ["other"] if unknown. *)

val tool_title : string -> Yojson.Safe.t -> string
(** [tool_title name input]: the command, the file's path or the name. Over
    120 bytes it is cut, between two characters, to at most 119 bytes, and
    "…" added. *)

val usage_used : Yojson.Safe.t -> int
(** Input, output and cache tokens, added. *)

val stop_reason_of_result : subtype:string -> is_error:bool -> Acp.stop_reason
