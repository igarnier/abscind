(** The agent role of ACP v1, as played by the mock and Claude adapters.

    This is the mirror image of [Acp_client]. An adapter process creates one
    agent on its stdin/stdout; [agentd] is the client on the other end.

    - {b Client to agent}: [initialize], [session/new], [session/prompt],
      [session/close], [session/delete] and the [session/cancel] notification
      are decoded and passed to the callbacks in {!handlers}; their results
      are encoded back.
    - {b Agent to client}: {!send_update} streams progress during a turn, and
      {!request_permission} asks the user to approve a tool call. Other
      requests to the client ([fs/*], [terminal/*]) have no wrapper here;
      send them with {!rpc}.

    {2 Concurrency}

    Each incoming request runs in its own fiber, as in [Acp_client]. In
    particular a [session/cancel] is handled while the [session/prompt] it
    cancels is still blocked in its handler, which is what makes cancellation
    possible.

    {2 Errors}

    A handler returning [Error e] sends [e] as the error response; see
    {!Acp.Error} for which code fits which case. An exception raised by a
    handler is reported as [Internal_error]. Params this module decodes and
    finds malformed get [Invalid_params], and unknown methods
    [Method_not_found].

    {2 Initialization}

    The client must call [initialize] first. Until it has succeeded, any
    other request fails with [Invalid_request], and notifications are
    logged and dropped; the {!handlers} are never called. [initialize] may
    be repeated, and is answered the same way each time. *)

(** {1 Handlers for client requests} *)

type handlers = {
  on_new_session :
    cwd:string ->
    additional_directories:string list ->
    mcp_servers:Yojson.Safe.t list ->
    system_prompt:string option ->
    (string, Jsonrpc.Error.t) result;
      (** [session/new]: create a session and return its ID, which every
          later message about the session carries. [mcp_servers] are the
          client's server descriptions, passed through undecoded. *)
  on_prompt :
    session_id:string ->
    prompt:Acp.content_block list ->
    (Acp.stop_reason, Jsonrpc.Error.t) result;
      (** [session/prompt]: run one turn. Block until it ends, streaming
          progress with {!send_update} meanwhile, and return why it ended. If
          the turn was cancelled, return {!Acp.Cancelled}. For an unknown
          session, return {!Acp.Error.session_not_found}. *)
  on_cancel : session_id:string -> unit;
      (** [session/cancel] notification: stop the running turn as soon as
          possible. The pending {!field-on_prompt} should then return
          {!Acp.Cancelled}. Nothing is sent back. *)
  on_load_session :
    session_id:string -> cwd:string -> mcp_servers:Yojson.Safe.t list -> (unit, Jsonrpc.Error.t) result;
      (** [session/load]: reopen an earlier session, replaying its
          conversation to the client with {!send_update} before returning.
          Only called if the agent advertises it ([load_session] in
          {!Acp.agent_capabilities}); otherwise answer
          [Jsonrpc.Error.method_not_found]. For an unknown session, return
          {!Acp.Error.resource_not_found}. *)
  on_resume_session :
    session_id:string -> cwd:string -> mcp_servers:Yojson.Safe.t list -> (unit, Jsonrpc.Error.t) result;
      (** [session/resume]: as {!field-on_load_session}, without the
          replay. Advertised with [session_resume]. *)
  on_close : session_id:string -> unit;
      (** [session/close]: stop any running turn and release the session's
          resources. *)
  on_delete : session_id:string -> unit;
      (** [session/delete]: like {!field-on_close}, and also forget what the
          agent itself keeps of the session. What the program behind it stores
          is that program's: the Claude adapter leaves Claude's transcript,
          and [session/load] finds it again. *)
  on_list : unit -> Acp.session_info list;
      (** [session/list]: every live session. Filtering by [cwd] is done by
          this module. Only called if the agent advertises it (see
          {!Acp.agent_capabilities}). *)
  on_config_options : session_id:string -> Yojson.Safe.t list;
      (** The session's config options (ACP's [SessionConfigOption]s: [id],
          [name], [category], [type: "select"], [currentValue], [options]),
          returned as [configOptions] by [session/new], [session/load] and
          [session/resume]; none: the field is left out. *)
  on_set_config_option :
    session_id:string -> config_id:string -> value:Yojson.Safe.t -> (Yojson.Safe.t list, Jsonrpc.Error.t) result;
      (** [session/set_config_option]: change one, and return all the
          session's options as they now are ([configOptions] of the
          result). *)
}
(** Callbacks for the requests and notifications a client sends. The session
    IDs they receive are not validated: they come straight from the client
    and may be unknown. Per the spec, closing or deleting an unknown session
    still succeeds, and cancelling one is ignored. *)

(** {1 Agent} *)

type t
(** An agent connected to one client. *)

val create :
  sw:Eio.Switch.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  input:Eio.Buf_read.t ->
  write:(string -> unit) ->
  agent_info:Yojson.Safe.t ->
  capabilities:Yojson.Safe.t ->
  handlers:handlers ->
  t
(** [create ~sw ~clock ~input ~write ~agent_info ~capabilities ~handlers]
    creates an agent and starts reading newline-delimited JSON-RPC messages
    from [input] right away, as [Acp_client.create] does.

    [agent_info] ([{"name", "version"}]) and [capabilities] (usually from
    {!Acp.agent_capabilities}) are returned to the client in the
    [initialize] result. Besides calling {!handlers}, the agent answers these
    requests itself:

    - [initialize]: answers with {!Acp.protocol_version} whatever version
      the client asks for, as the spec's version negotiation requires: it is
      the requested version if the client asked for it, and otherwise the
      latest one this agent supports. Deciding whether to continue is up to
      the client. Fails with [Invalid_params] only if [protocolVersion] is
      missing.
    - [authenticate], [logout]: succeed without doing anything.
    - [session/list] calls {!field-on_list}, applies the optional [cwd]
      filter, and returns everything in one page. Since no [nextCursor] is
      ever returned, a request with a [cursor] fails with [Invalid_params],
      as the spec recommends for invalid cursors.

    Session modes are not supported: [session/set_mode] fails with
    [Method_not_found] like any unknown method. Config options are the
    handlers' ({!field-on_config_options}, {!field-on_set_config_option}). *)

val no_config_options : session_id:string -> Yojson.Safe.t list
(** For an agent without config options. *)

val config_options_unsupported :
  session_id:string -> config_id:string -> value:Yojson.Safe.t -> (Yojson.Safe.t list, Jsonrpc.Error.t) result
(** Answers [session/set_config_option] with [Method_not_found]. *)

val rpc : t -> Jsonrpc.Peer.t
(** The underlying JSON-RPC peer, for requests this module does not wrap,
    such as [fs/read_text_file] or [terminal/create] (see the
    [Acp.*_params] builders). *)

(** {1 Agent to client} *)

val send_update : t -> session_id:string -> update:Yojson.Safe.t -> unit
(** Sends a [session/update] notification. [update] is usually built with
    one of the {!Acp} update constructors ({!Acp.agent_message_chunk},
    {!Acp.tool_call}, ...). Failures (a closed connection) are logged, not
    raised, so a turn can keep going and notice the closure elsewhere. *)

val request_permission :
  t ->
  session_id:string ->
  tool_call:Yojson.Safe.t ->
  options:Acp.permission_option list ->
  string option
(** Sends [session/request_permission] and blocks until the client answers,
    without timeout: the user may take a while. Returns the [optionId] of the
    chosen option, or [None] if the request was cancelled, failed, or got a
    malformed answer. Failures are logged. *)

val notify :
  t -> string -> Yojson.Safe.t -> (unit, Jsonrpc.Peer.failure) result
(** [notify t method_ params] sends an arbitrary notification. *)

val await_closed : t -> unit
(** Suspends the calling fiber until the connection to the client is gone,
    typically because the client closed its end or died. An adapter should
    then clean up and exit, rather than outlive its client. *)

val flush : ?timeout:float -> t -> (unit, Jsonrpc.Peer.failure) result
(** Waits until every message sent so far is written (see
    {!Jsonrpc.Peer.flush}). Messages are written by a fiber of their own, so
    an adapter about to exit calls this first, or its last answers may be
    lost. *)

val settle : ?timeout:float -> t -> (unit, Jsonrpc.Peer.failure) result
(** The same, and first until each request being handled has its answer (see
    {!Jsonrpc.Peer.settle}): for an adapter that ends its turns and exits. *)
