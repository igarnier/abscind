(** The subset of the Agent Client Protocol (ACP) v1 used by this project.

    ACP is JSON-RPC 2.0 between a {e client} (here, [agentd]) and an {e agent}
    (here, the mock and Claude adapters). This module only deals with message
    {e payloads}: the [params] of requests and notifications and the [result]
    of responses. Framing and request/response matching live in [Jsonrpc]; the
    role-specific dispatch lives in [Acp_client] and [Acp_agent].

    {2 Design}

    Only the parts that [agentd] or the adapters must {e interpret} are typed:
    content blocks, stop reasons, the envelope of session updates, and
    permission requests. Everything else, notably the body of a session update
    and tool calls, stays as {!json}. ACP is extensible, and passing unknown
    fields through untouched is worth more than a closed OCaml type that has to
    follow every schema addition.

    {2 Conventions}

    - Field names on the wire are camelCase ([sessionId], [toolCallId], ...);
      OCaml labels are snake_case.
    - Builders leave out optional fields that are absent rather than emitting
      [null].
    - Decoders ([*_of_json], [*_of_params]) return [Error message] with a
      human-readable message suitable for a JSON-RPC error response. *)

type json = Yojson.Safe.t

val protocol_version : int
(** The ACP protocol version spoken by both roles ([1]). Sent by the client in
    [initialize]; the agent answers with it whatever version it is asked for,
    and the client goes on only if that is its own. *)

(** {1 Error codes}

    ACP uses the standard JSON-RPC codes ({!Jsonrpc.Error.code}) and adds
    these. Per the spec, a receiver must treat any code it does not recognize
    as a generic failure, and implementation-specific codes should stay
    outside [-32768]..[-32000] and [-32899]..[-32800], which JSON-RPC and ACP
    reserve.

    The spec also says which standard code fits where: [Invalid_params] for
    malformed or unsupported params, [Method_not_found] for a method that is
    not implemented or not advertised, and [Invalid_request] for a request
    other than [initialize] before initialization. *)

module Error : sig
  type code =
    | Auth_required
        (** [-32000]: the request needs authentication first. *)
    | Resource_not_found
        (** [-32002]: a referenced resource, such as a session, file or
            terminal, does not exist. *)
    | Request_cancelled
        (** [-32800]: the request was cancelled before it completed. *)

  val int_of_code : code -> int

  val code_of : Jsonrpc.Error.t -> code option
  (** The ACP code of an error, if it has one. *)

  val make : ?data:json -> code -> string -> Jsonrpc.Error.t
  val auth_required : ?data:json -> string -> Jsonrpc.Error.t
  val resource_not_found : ?data:json -> string -> Jsonrpc.Error.t
  val request_cancelled : ?data:json -> string -> Jsonrpc.Error.t

  val session_not_found : session_id:string -> Jsonrpc.Error.t
  (** [Resource_not_found] with [data.sessionId] set, as the spec asks for a
      session-scoped request naming an unknown session. *)

  val terminal_not_found : terminal_id:string -> Jsonrpc.Error.t
  (** [Resource_not_found] with [data.terminalId] set, for a [terminal/*]
      request naming an unknown terminal. *)
end

(** {1 JSON helpers}

    Small combinators for building and inspecting {!json} values. Accessors
    return [None] when the value is not an object, the key is missing, or the
    member has the wrong type. *)

val obj : (string * json) list -> json
(** [obj fields] is [`Assoc fields]. *)

val str : string -> json
val int : int -> json
val bool : bool -> json

val list : ('a -> json) -> 'a list -> json
(** [list f xs] is a JSON array of [f] applied to each element of [xs]. *)

val member : string -> json -> json option
(** [member key json] is the value of field [key] of object [json]. *)

val string_member : string -> json -> string option

val int_member : string -> json -> int option
(** Also accepts [`Intlit] values that fit in an OCaml [int]. *)

val bool_member : string -> json -> bool option
val list_member : string -> json -> json list option

val assoc_member : string -> json -> json option
(** [assoc_member key json] is the member [key] if it is itself an object. *)

(** {1 Content blocks}

    The units of a prompt and of message content. *)

type resource_link = {
  uri : string;
  name : string;
  mime_type : string option;  (** [mimeType] on the wire. *)
}

type content_block =
  | Text of string  (** [{"type": "text", "text": ...}] *)
  | Resource_link of resource_link  (** [{"type": "resource_link", ...}] *)
  | Raw of json
      (** Any other block type (image, audio, embedded resource, ...), kept
          verbatim and re-encoded unchanged. *)

val content_block_of_json : json -> (content_block, string) result
(** Fails if [json] is not an object, has no [type], or is a [text] /
    [resource_link] block that is missing a required field. *)

val content_block_to_json : content_block -> json

val prompt_of_json : json -> (content_block list, string) result
(** Decodes a prompt, i.e. a JSON array of content blocks. Fails on the first
    invalid block. *)

val prompt_to_json : content_block list -> json

val text_content : string -> json
(** [text_content s] is the JSON of [Text s]. *)

(** {1 Stop reasons}

    Why a [session/prompt] turn ended; the [stopReason] of its result. *)

type stop_reason =
  | End_turn  (** The model finished its turn. *)
  | Max_tokens  (** The token limit was reached. *)
  | Max_turn_requests  (** The limit on model requests in one turn was reached. *)
  | Refusal  (** The agent refused to continue. *)
  | Cancelled  (** The client cancelled the turn with [session/cancel]. *)
  | Other_stop of string  (** A value this module does not know about. *)

val stop_reason_of_string : string -> stop_reason
(** Total: unknown strings map to [Other_stop]. *)

val string_of_stop_reason : stop_reason -> string
(** Inverse of {!stop_reason_of_string}. *)

(** {1 Session updates}

    [session/update] is a notification from agent to client that streams the
    progress of a turn. Its params are [{"sessionId", "update"}], where
    [update] is an object whose [sessionUpdate] field gives its kind. *)

type session_update = {
  session_id : string;
  update : json;  (** The whole [update] object, including [sessionUpdate]. *)
  kind : string;  (** The value of [update.sessionUpdate]. *)
}

val valid_session_id : string -> bool
(** A session id fit to be a key and a URL path segment: 1 to 128
    characters, letters, digits and [-_.:], the first a letter or digit.
    Ids the other side chooses are checked with it before use. *)

val session_update_of_params : json -> (session_update, string) result
(** Decodes the params of a received [session/update]. *)

val session_update_params : session_id:string -> update:json -> json
(** Builds the params of a [session/update]; [update] is usually one of the
    constructors below. *)

(** {2 Update constructors}

    Each returns an [update] object for {!session_update_params}. *)

val user_message_chunk : text:string -> json
(** A piece of the user's message ([user_message_chunk]), as replayed by
    [session/load]. *)

val agent_message_chunk : text:string -> json
(** A piece of the agent's visible reply ([agent_message_chunk]). *)

val agent_thought_chunk : text:string -> json
(** A piece of the agent's reasoning ([agent_thought_chunk]). *)

val tool_call :
  tool_call_id:string ->
  title:string ->
  ?name:string ->
  kind:string ->
  status:string ->
  ?raw_input:json ->
  ?content:json list ->
  unit ->
  json
(** Announces a new tool call ([tool_call]).

    @param kind
      one of ACP's tool kinds: ["read"], ["edit"], ["delete"], ["move"],
      ["search"], ["execute"], ["think"], ["fetch"], ["switch_mode"],
      ["other"].
    @param status
      ["pending"], ["in_progress"], ["completed"] or ["failed"].
    @param name the underlying tool name, if different from [title].
    @param raw_input the tool's input, passed through as [rawInput].
    @param content tool call content items, e.g. from {!tool_call_content}. *)

val tool_call_update :
  tool_call_id:string -> ?status:string -> ?content:json list -> unit -> json
(** Updates a tool call previously announced with {!tool_call}
    ([tool_call_update]). Only the given fields change. *)

val tool_call_content : string -> json
(** A tool call content item wrapping a text block:
    [{"type": "content", "content": {"type": "text", ...}}]. *)

val plan : entries:json list -> json
(** The agent's current plan ([plan]); [entries] replaces any earlier plan. *)

val usage_update : used:int -> size:int -> ?cost:float * string -> unit -> json
(** Context window usage ([usage_update]): [used] of [size] tokens, and
    optionally a cost as [(amount, currency)]. *)

val notice :
  severity:string -> title:string -> ?description:string -> unit -> json
(** A user-facing notice ([notice]). *)

(** {1 Permission requests}

    [session/request_permission] is a request from agent to client, asking the
    user to approve a tool call. The client answers with the chosen option, or
    with a cancelled outcome (e.g. when the turn is cancelled). *)

type permission_option = {
  option_id : string;  (** [optionId]: echoed back when selected. *)
  name : string;  (** Label shown to the user. *)
  kind : string;
      (** ["allow_once"], ["allow_always"], ["reject_once"] or
          ["reject_always"]. *)
}

type permission_request = {
  session_id : string;
  tool_call : json;  (** The tool call being approved, kept verbatim. *)
  options : permission_option list;
}

val permission_option_of_json : json -> (permission_option, string) result
val permission_option_to_json : permission_option -> json

val permission_request_of_params : json -> (permission_request, string) result
(** Decodes the params of a received [session/request_permission]. *)

val permission_response_selected : string -> json
(** The result when the user picked the option with this [optionId]. *)

val permission_response_cancelled : json
(** The result when no option was picked. *)

val permission_outcome_of_response : json -> string option
(** Decodes a permission result: [Some option_id] if an option was selected,
    [None] if cancelled or malformed. *)

(** {1 Client to agent}

    Params built by the client and results built by the agent for the
    requests the client sends. *)

(** {2 [initialize]} *)

val client_info : name:string -> version:string -> json
(** An implementation descriptor, [{"name", "version"}]. *)

val client_capabilities : unit -> json
(** What [agentd] supports: [fs/read_text_file], [fs/write_text_file] and
    [terminal/*]. *)

val initialize_params :
  client_info:json -> ?capabilities:json -> unit -> json
(** [capabilities] defaults to {!client_capabilities}. *)

val agent_capabilities :
  ?load_session:bool ->
  ?prompt_image:bool ->
  ?prompt_audio:bool ->
  ?embedded_context:bool ->
  ?mcp_http:bool ->
  ?mcp_sse:bool ->
  ?session_close:bool ->
  ?session_list:bool ->
  ?session_resume:bool ->
  unit ->
  json
(** Builds [agentCapabilities]. Every flag defaults to [false] except
    [session_close], which defaults to [true] and advertises
    [session/close]. [session_list] advertises [session/list] and
    [session_resume] [session/resume]; clients must not call them otherwise.
    All three go under [sessionCapabilities]. [load_session] advertises
    [session/load] ([loadSession]). *)

val initialize_result : agent_info:json -> ?capabilities:json -> unit -> json
(** The agent's answer to [initialize]. [capabilities] defaults to
    [agent_capabilities ()]. No authentication methods are advertised. *)

(** {2 Sessions} *)

val new_session_params :
  cwd:string ->
  ?additional_directories:string list ->
  ?mcp_servers:json list ->
  ?system_prompt:string ->
  unit ->
  json
(** Params of [session/new]. [cwd] must be absolute. Empty lists are left
    out. *)

val new_session_result : session_id:string -> json
(** Result of [session/new]. Session modes and config options are not
    advertised, so the result only carries [sessionId]. *)

(** {2 Listing sessions} *)

type session_info = {
  session_id : string;
  cwd : string;  (** Absolute working directory of the session. *)
  title : string option;  (** Human-readable title, if any. *)
  updated_at : string option;
      (** [updatedAt]: ISO 8601 time of the last activity, if known. *)
}
(** One entry of a [session/list] result. *)

val session_info_to_json : session_info -> json
val session_info_of_json : json -> (session_info, string) result

val list_sessions_params : ?cwd:string -> ?cursor:string -> unit -> json
(** Params of [session/list]. [cwd] restricts the result to sessions with
    that working directory; [cursor] asks for the page after a previous
    result's [nextCursor]. *)

val list_sessions_result :
  sessions:session_info list -> ?next_cursor:string -> unit -> json
(** Result of [session/list]. Without [next_cursor], this is the last
    page. *)

val list_sessions_result_of_json :
  json -> (session_info list * string option, string) result
(** Decodes a [session/list] result into the sessions and the
    [nextCursor], if any. *)

(** {2 Turns} *)

val prompt_params : session_id:string -> prompt:content_block list -> json
(** Params of [session/prompt]. *)

val prompt_result : stop_reason:stop_reason -> json
(** Result of [session/prompt], sent when the turn ends. *)

val cancel_params : session_id:string -> json
(** Params of the [session/cancel] notification. *)

val close_params : session_id:string -> json
(** Params of [session/close]. *)

val delete_params : session_id:string -> json
(** Params of [session/delete]. *)

(** {1 Agent to client: file system and terminals}

    Params built by the agent and results built by the client for the
    requests the agent sends. Paths are absolute. *)

val read_text_file_params :
  session_id:string -> path:string -> ?line:int -> ?limit:int -> unit -> json
(** Params of [fs/read_text_file]. [line] is 1-based; [limit] is a number of
    lines. *)

val write_text_file_params :
  session_id:string -> path:string -> content:string -> json
(** Params of [fs/write_text_file]. *)

val terminal_create_params :
  session_id:string ->
  command:string ->
  ?args:string list ->
  ?env:(string * string) list ->
  ?cwd:string ->
  ?output_byte_limit:int ->
  unit ->
  json
(** Params of [terminal/create]. [env] is a list of [(name, value)] pairs
    added to the command's environment. [output_byte_limit] caps the retained
    output; older output is dropped first. *)

val terminal_id_params : session_id:string -> terminal_id:string -> json
(** Params of [terminal/output], [terminal/wait_for_exit], [terminal/kill] and
    [terminal/release]. *)

type exit_status =
  | Exited of int  (** Exited normally with this code. *)
  | Signaled of int
      (** Killed by this signal, numbered like [Sys.sigkill]: OCaml's own
          negative numbers for the signals it knows, the system's number
          otherwise. This is what [Eio.Process.await] reports. *)
  | Unknown
      (** Ended, or made to end, but how is not known: its exit could not be
          awaited (Workspace kills it then). *)
(** How a terminal process ended. *)

val signal_name : int -> string
(** [signal_name n] is the POSIX name of signal [n] (e.g. ["SIGKILL"] for
    [Sys.sigkill]), or [n] in decimal for a signal OCaml does not know. *)

external signal_number : int -> int = "abscind_signal_number" [@@noalloc]
(** [signal_number n] is the system's number of signal [n] (9 for
    [Sys.sigkill]), or [n] itself for a signal OCaml does not know. *)

val terminal_exit_status : exit_status -> json
(** Result of [terminal/wait_for_exit], and the [exitStatus] of
    {!terminal_output_result}: [{"exitCode": n}] or [{"signal": name}], with
    the name from {!signal_name}, or [{}] for [Unknown] (neither field).

    The spec types [signal] as a string without fixing its format; POSIX names
    are the readable choice. Absent fields are left out rather than [null],
    which the schema allows since both are optional. *)

val terminal_output_result :
  output:string -> truncated:bool -> exit_status:exit_status option -> json
(** Result of [terminal/output]. [exit_status] is [None] while the process is
    still running; [exitStatus] is then left out. *)

(** {1 Utilities} *)

val uuid : unit -> string
(** A random RFC 4122 version 4 UUID in its lowercase 36-character form. Not
    cryptographically strong. *)
