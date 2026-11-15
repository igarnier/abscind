(** The workspace that ACP [fs/*] and [terminal/*] requests act on.

    [agentd] implements the client side of those methods with this module:
    file reads and writes, and background processes ("terminals") whose
    output the agent polls. Everything is relative to a single root
    directory.

    {2 Path checks}

    Paths sent by the agent are checked in two steps:

    + {!resolve} rejects, from the string alone, any path that does not lead
      below the root: absolute paths elsewhere, and [..] that climbs out.
    + Every access then goes through a directory handle opened on the root.
      Eio refuses to follow a symlink out of it, at the moment the file is
      opened (on Linux, the kernel enforces it with [openat2]), so a symlink
      created later cannot redirect an access. Symlinks with an absolute
      target are refused even when they point inside the root; relative ones
      that stay inside work.

    {2 What this is not}

    This catches an agent that sends a wrong path. It is {e not} a security
    boundary:

    - Terminal commands are unrestricted. Only their starting directory is
      checked; the process can read, write and run anything [agentd] can, and
      inherits [agentd]'s environment.
    - Agents that do their own I/O instead of calling [fs/*] and
      [terminal/*] (the Claude adapter, for one) never come through here.

    [agentd] is meant to run, with its adapter, in one container per session,
    and that container is the boundary.

    {2 Blocking}

    File and terminal operations go through Eio, so a slow one suspends only
    the calling fiber. *)

type t
(** A workspace. All its terminals share one ID space. *)

type exit_status = Acp.exit_status = Exited of int | Signaled of int
(** How a terminal process ended; see {!Acp.exit_status}. *)

val create :
  sw:Eio.Switch.t ->
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  mgr:_ Eio.Process.mgr ->
  root:string ->
  output_limit:int ->
  t
(** [create ~sw ~fs ~mgr ~root ~output_limit] opens a workspace on the
    existing directory [root].

    [root] is canonicalized with [realpath] and opened through [fs], which
    must be the file system root ([Eio.Stdenv.fs]). Raises if [root] does not
    exist or is not a directory. The directory handle, terminal processes and
    their output readers belong to [sw]; processes are killed at the latest
    when it finishes. [output_limit] is the default number of output bytes a
    terminal keeps. *)

val root : t -> string
(** The canonical absolute path of the root. *)

val resolve : t -> string -> (string, string) result
(** [resolve t path] is the absolute path that [path] names below the root, or
    [Error message] if it leads elsewhere. This is the first, purely lexical,
    check described above; the file system is not consulted.

    A relative [path] is taken relative to the root, and an absolute one must
    start with {!root}. [.] and [..] are resolved on the string, and [..] may
    not climb above the root, even if a later segment would come back. The
    root itself is accepted. Symlinks are not resolved: the result can still
    be refused on access. *)

(** {1 Files} *)

val read_text_file :
  t ->
  path:string ->
  line:int option ->
  limit:int option ->
  (string, string) result
(** Reads the file at [path], checked as described above. With [line],
    output starts at that 1-based line; with [limit], at most that many lines
    are returned. The whole file is loaded into memory either way.

    Errors are short messages prefixed with [path], e.g. ["x: no such file or
    directory"]. A symlink out of the workspace is reported as permission
    denied. *)

val write_text_file :
  t -> path:string -> content:string -> (unit, string) result
(** Writes [content] to the file at [path], checked as described above. The
    file is created with mode [0o644] or truncated, and missing parent
    directories are created with mode [0o755]. Errors are reported as for
    {!read_text_file}; writing to the root itself is an error. *)

(** {1 Terminals}

    A terminal is a background process with an output buffer. Its stdin is
    empty, and stdout and stderr are merged into one buffer. Terminals are
    identified by strings of the form ["term-N"].

    {!output}, {!wait_for_exit}, {!kill} and {!release} only fail when the
    terminal ID is unknown (or was released). *)

val create_terminal :
  t ->
  command:string ->
  args:string list ->
  env:(string * string) list ->
  cwd:string option ->
  output_byte_limit:int option ->
  (string, string) result
(** Starts [command] with [args] and returns its terminal ID.

    @param env
      variables set on top of [agentd]'s own environment, replacing inherited
      variables with the same name.
    @param cwd
      the working directory, checked like any other path, and required to be
      an existing directory. Defaults to the root. Only this is checked: the
      command itself can access anything [agentd] can.
    @param output_byte_limit
      how many bytes of output to keep, overriding the workspace's
      [output_limit]. Past the limit the oldest output is dropped and the
      buffer is marked truncated. The cut is at a byte boundary, so it may
      split a UTF-8 character.

    Fails if [cwd] is refused or is not a directory, or if the command cannot
    be started (e.g. it is not found). *)

val output :
  t -> terminal_id:string -> (string * bool * exit_status option, string) result
(** [(output, truncated, exit)]: the output kept so far, whether any was
    dropped, and the exit status ([None] while the process runs). Once the
    exit status is set, the output is complete. *)

val wait_for_exit :
  t -> terminal_id:string -> (exit_status, string) result
(** Suspends the calling fiber until the process exits, and returns its exit
    status. The exit is only reported once all its output has been read, so
    a following {!output} sees all of it. *)

val kill : t -> terminal_id:string -> (unit, string) result
(** Sends [SIGKILL] to the process. The terminal stays, so its output and
    exit status can still be read. Does nothing if the process already
    exited. *)

val release : t -> terminal_id:string -> (unit, string) result
(** Kills the process if it is still running and forgets the terminal: later
    calls with this ID fail. Fibers already in {!wait_for_exit} still get the
    exit status. *)

val close_all : t -> unit
(** Kills and forgets every terminal. *)
