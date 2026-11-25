(** The client role of ACP v1, as played by [agentd].

    An ACP client drives an agent over a single JSON-RPC connection, usually
    the agent's stdin/stdout. It works in two directions:

    - {b Client to agent}: {!initialize}, {!new_session}, {!prompt},
      {!cancel} and {!close_session} send requests and notifications and
      decode their results.
    - {b Agent to client}: while a turn runs, the agent streams
      [session/update] notifications and sends requests of its own (permission
      prompts, file access, terminals). These are decoded and passed to the
      callbacks in {!handlers}, and their results are encoded back.

    This module only handles the wire format. What those requests actually do
    (approval policy, path confinement, process management) is up to the
    caller's handlers.

    {2 Concurrency}

    Each incoming request runs in its own fiber, so a handler may block (for
    example, a permission prompt waiting for a human) without stalling the
    connection or other requests. Calls from the client side are safe to make
    from several fibers at once; writes are serialized.

    {2 Sessions named by the agent (A4)}

    A connection's sessions are those it opened: the id in
    {!new_session}'s result, recorded as the result is read (before
    anything the agent sends after it), and the id given to {!load_session}
    or {!resume_session}, recorded before the request is sent (a load's
    replay comes before its answer) and forgotten once the agent refuses it.
    What the agent sends may name only those:

    {v
    method                       sessionId absent             present, not this connection's
    session/update               dropped (decoder: required)  dropped
    session/request_permission   Invalid_params (required)    Invalid_params
    fs/*, terminal/*             served                       Invalid_params
    v}

    fs/* and terminal/* carry the field in ACP, but the workspace that
    serves them is not per session, so an absent one is not refused (the
    mock adapter omits it). So one session's agent cannot add to another's
    updates or put a permission request before the user under another's
    name. The first refusal on a connection is logged with the id (if it is
    a valid one), the others counted and logged when the connection closes.
    {!serve}, called directly (relay mode), checks no session.

    {2 Errors}

    Client calls return a {!Jsonrpc.Peer.failure}: [Remote e] for an error
    response from the agent, a local condition (closed connection, timeout,
    failed write), or [Bad_result] when the agent's answer is unusable. *)

(** {1 Handlers for agent requests} *)

type handlers = {
  on_update : Acp.session_update -> unit;
      (** Called for each valid [session/update] notification. Invalid ones
          are logged and dropped. *)
  on_permission : Acp.permission_request -> string option;
      (** [session/request_permission]: return [Some option_id] for the
          selected option, or [None] to answer with a cancelled outcome. May
          block until the user decides. *)
  on_read_file :
    path:string ->
    line:int option ->
    limit:int option ->
    (string, Jsonrpc.Error.t) result;
      (** [fs/read_text_file]: return the file content, starting at 1-based
          [line] and limited to [limit] lines when given. *)
  on_write_file :
    path:string -> content:string -> (unit, Jsonrpc.Error.t) result;
      (** [fs/write_text_file]: create or overwrite the file. *)
  on_terminal_create :
    command:string ->
    args:string list ->
    env:(string * string) list ->
    cwd:string option ->
    output_byte_limit:int option ->
    (string, Jsonrpc.Error.t) result;
      (** [terminal/create]: start [command] with [args] in the background and
          return a new terminal ID. [env] holds variables to set on top of the
          inherited environment. *)
  on_terminal_output :
    terminal_id:string ->
    (string * bool * Acp.exit_status option, Jsonrpc.Error.t) result;
      (** [terminal/output]: return [(output, truncated, exit)], where [exit]
          is [None] while the process is running. *)
  on_terminal_wait : terminal_id:string -> (Acp.exit_status, Jsonrpc.Error.t) result;
      (** [terminal/wait_for_exit]: block until the process exits. *)
  on_terminal_kill : terminal_id:string -> (unit, Jsonrpc.Error.t) result;
      (** [terminal/kill]: kill the process but keep the terminal, so its
          output can still be read. *)
  on_terminal_release : terminal_id:string -> (unit, Jsonrpc.Error.t) result;
      (** [terminal/release]: kill the process if it is still running and
          forget the terminal. *)
}
(** Callbacks for the requests and notifications an agent sends.

    Paths and IDs are passed through as the agent sent them: the handler must
    validate them (e.g. confine paths to a workspace). Session ids are
    checked first (see {e Sessions named by the agent} above): handlers
    only see this connection's sessions.

    Returning [Error e] sends [e] as the error response. The spec asks for
    {!Acp.Error.resource_not_found} for a missing file or an unknown
    terminal, and [Method_not_found] for a capability that was not
    advertised. An exception raised by a handler is logged and reported to
    the agent as [Internal_error]. Params this module decodes and finds
    malformed get [Invalid_params], and methods not listed here
    [Method_not_found]. *)

val default_handlers : on_update:(Acp.session_update -> unit) -> handlers
(** Handlers that only receive updates. Permission requests get a cancelled
    outcome, and every file and terminal request fails with
    [Method_not_found]. Useful when the client does not advertise those
    capabilities. *)

val serve :
  handlers -> string -> Yojson.Safe.t -> (Yojson.Safe.t, Jsonrpc.Error.t) result
(** [serve handlers method_ params] answers one agent -> client request
    (permission, fs, terminal) with [handlers], as a client created with them
    would: for a relay that serves some requests itself and forwards the
    rest. Unknown methods get [Method_not_found]. *)

(** {1 Connection} *)

type t
(** A client connected to one agent. *)

val create :
  sw:Eio.Switch.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  input:Eio.Buf_read.t ->
  write:(string -> unit) ->
  handlers:handlers ->
  t
(** [create ~sw ~clock ~input ~write ~handlers] creates a client and starts
    reading newline-delimited JSON-RPC messages from [input] right away.

    [write] is called with one complete message line (newline included) at a
    time. The read loop and the fibers that handle incoming requests belong to
    [sw]. The connection is closed when [input] reaches end of file, after
    which pending and new calls fail. *)

val rpc : t -> Jsonrpc.Peer.t
(** The underlying JSON-RPC peer, for requests this module does not wrap. *)

val set_handlers : t -> handlers -> unit
(** Replaces the handlers. Requests already running keep the old ones. *)

(** {1 Client to agent} *)

val initialize :
  t -> client_info:Yojson.Safe.t -> ?capabilities:Yojson.Safe.t -> unit ->
  (Yojson.Safe.t, Jsonrpc.Peer.failure) result
(** Sends [initialize] with {!Acp.protocol_version} and returns the agent's
    raw result, which is also kept for {!agent_capabilities}.

    Following the spec's version negotiation, the agent answers with the
    version it will speak. If that is not {!Acp.protocol_version}, the
    connection is closed and [Bad_result] is returned; the caller should tell
    the user and stop the agent.

    [client_info] is usually built with {!Acp.client_info}. [capabilities]
    defaults to {!Acp.client_capabilities}; it should match the [handlers]
    that are actually implemented. Times out after 30 seconds. *)

val agent_capabilities : t -> Yojson.Safe.t option
(** The [agentCapabilities] from the last successful {!initialize}, or [None]
    if it has not completed. *)

val new_session :
  t ->
  cwd:string ->
  ?additional_directories:string list ->
  ?mcp_servers:Yojson.Safe.t list ->
  ?system_prompt:string ->
  ?claim:(string -> bool) ->
  unit ->
  (string, Jsonrpc.Peer.failure) result
(** Sends [session/new] and returns the new session ID. [cwd] should be an
    absolute path. Times out after 30 seconds.

    The agent chooses the id. [claim id] (default: always [true]) is the
    caller's say on it, asked as the result is read, before the id is the
    connection's: [false] (an id already another session's, say) leaves
    the connection without it, so nothing the agent sends under it is
    accepted, and the call returns [Bad_result]. It must not block. *)

val prompt :
  t ->
  session_id:string ->
  prompt:Acp.content_block list ->
  (Acp.stop_reason, Jsonrpc.Peer.failure) result
(** Sends [session/prompt] and blocks until the turn ends, returning why it
    ended. Updates and agent requests arrive through the handlers meanwhile.

    There is no timeout: a turn may legitimately take a long time. To stop
    one, call {!cancel} from another fiber; the agent should then end the turn
    with {!Acp.Cancelled}. *)

val list_sessions :
  t ->
  ?cwd:string ->
  ?cursor:string ->
  unit ->
  (Acp.session_info list * string option, Jsonrpc.Peer.failure) result
(** Sends [session/list] and returns one page of sessions, with the cursor
    for the next page if there is one. [cwd] keeps only the sessions with
    that working directory. Only call it if the agent advertises
    [sessionCapabilities.list] (see {!agent_capabilities}). Times out after
    30 seconds. *)

val cancel : t -> session_id:string -> (unit, Jsonrpc.Peer.failure) result
(** Sends the [session/cancel] notification. Returns as soon as it is written;
    the running {!prompt} returns once the agent has wound down. *)

val load_session :
  t -> session_id:string -> cwd:string -> ?mcp_servers:Yojson.Safe.t list -> unit ->
  (unit, Jsonrpc.Peer.failure) result
(** [session/load]: reopen an earlier session; the agent replays its
    conversation as [session/update] notifications (to [on_update]) before
    answering. *)

val resume_session :
  t -> session_id:string -> cwd:string -> ?mcp_servers:Yojson.Safe.t list -> unit ->
  (unit, Jsonrpc.Peer.failure) result
(** [session/resume]: reopen an earlier session, without a replay. *)

val close_session : t -> session_id:string -> (unit, Jsonrpc.Peer.failure) result
(** Sends [session/close] so the agent can release the session's resources.
    An agent that does not implement it ([Method_not_found]) counts as
    success, since
    the caller is expected to stop the process anyway. Times out after 5
    seconds. *)
