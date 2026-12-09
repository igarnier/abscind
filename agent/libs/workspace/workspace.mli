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

type exit_status = Acp.exit_status = Exited of int | Signaled of int | Unknown
(** How a terminal process ended; see {!Acp.exit_status}. *)

(** Why an operation failed. Paths are the ones the caller passed, not the
    resolved ones. *)
type error =
  | Outside_workspace of string
      (** The path does not lead below the root (the first check above). *)
  | Not_found of string  (** No such file or directory. *)
  | Not_a_directory of string
      (** A directory was expected: a terminal's [cwd], or a path component
          (including one that a write would have to create). *)
  | Is_a_directory of string
      (** A file was expected, e.g. reading or writing a directory. Writing
          to the root itself is reported this way too. *)
  | Permission_denied of string
      (** The file system refused the access. This is also how a symlink
          leading out of the root shows up (the second check above): the two
          cannot be told apart. *)
  | Too_large of string
      (** What a read would answer is over {!read_limit}: the agent is to
          read it in parts, with [line] and [limit] (hzw42jb4). *)
  | Io_error of { path : string; message : string }  (** Any other failure. *)
  | Command_not_found of string
      (** A terminal's command could not be found. *)
  | Spawn_failed of { command : string; message : string }
      (** A terminal's command could not be started for another reason. *)
  | Unknown_terminal of string
      (** No such terminal ID, or the terminal was released. *)
  | Terminal_failed of { id : string; message : string }
      (** The terminal's exit could not be awaited (why): the process was
          killed, best effort, and its status is unknown. *)

val read_limit : int
(** The most a read answers, in bytes of its content as JSON encodes it
    ({!json_length}): 8 MiB less 64 KiB, so that the whole answer fits in
    one line of 8 MiB, what our adapters read. More is {!Too_large}. *)

val json_length : string -> int
(** The length of a string's JSON encoding, quotes excluded, as Yojson
    writes it. *)

val error_message : error -> string
(** A one-line message, starting with the path, command or terminal ID
    concerned, e.g. ["x: no such file or directory"]. *)

(** {1 Running as the agent's user} *)

type run_as = { uid : int; gid : int; user : string; home : string }
(** Who the agent's processes run as (agentd --agent-user): starting them
    needs CAP_SETUID and CAP_SETGID. *)

val run_as_of_name : string -> (run_as, string) result
(** The user's uid, primary gid and home, from the password database. *)

val become : run_as -> unit
(** Makes the calling process that user, as {!spawn}'s [run_as] starts one:
    no supplementary groups, its gid, then its uid; with HOME, USER and
    LOGNAME from {!run_as_env}, which the caller puts in the environment of
    what it executes. For a process that is about to [exec] (agentd's
    [enter-cgroup]). Raises [Unix.Unix_error] without CAP_SETUID and
    CAP_SETGID. *)

val run_as_env : run_as -> (string * string) list
(** HOME, USER and LOGNAME for that user. *)

val spawn :
  sw:Eio.Switch.t ->
  _ Eio_unix.Process.mgr ->
  ?run_as:run_as ->
  ?pgid:int ->
  ?cwd:Eio.Fs.dir_ty Eio.Path.t ->
  ?env:(string * string) list ->
  stdin:_ Eio.Flow.source ->
  stdout:_ Eio.Flow.sink ->
  stderr:_ Eio.Flow.sink ->
  string list ->
  Eio_unix.Process.ty Eio.Resource.t
(** Starts a command (looked up in [PATH]) with the inherited environment,
    [env] overriding it. With [run_as], as that user, as {!become} makes
    one: Eio sets its gid and uid, and the caller must have no
    supplementary groups already when that is another user or group
    ([Invalid_argument] otherwise: agentd drops its own at start); HOME, USER and LOGNAME set. With [pgid], in that process group ([0]:
    a new one, whose id is the child's pid). With either, the streams must
    be file descriptors (pipes, files). *)

(** {1 Workspaces} *)

type signalled = [ `Sent | `Not_permitted | `Failed ]
(** A signal's outcome: sent (or its target already gone); refused with
    EPERM, every target; failed otherwise (the signaller says why). *)

type agent = {
  run_as : run_as;  (** The agent's user, who runs terminals and the fs helper. *)
  signal : int -> int -> signalled;
      (** How to signal its processes (pid, signal): a process of another
          user cannot be signalled by us without CAP_KILL (gsjee8gp), so the
          one who gives the user gives the way to signal its processes too. *)
  enter_cgroup : string option;
      (** agentd's executable, for a terminal given a cgroup: started with
          our rights through its [enter-cgroup --existing --agent-user USER
          DIR -- COMMAND ARGS], which enters [DIR], becomes [run_as] (its
          [user]: always this one) and executes the command. *)
}

val create :
  ?agent:agent ->
  ?fs_helper:string list ->
  sw:Eio.Switch.t ->
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  mgr:_ Eio_unix.Process.mgr ->
  root:string ->
  output_limit:int ->
  unit ->
  t
(** [create ~sw ~fs ~mgr ~root ~output_limit ()] opens a workspace on the
    existing directory [root]. Its terminals run as [agent]'s user, if
    given, and are signalled with its [signal]. A terminal is signalled only
    while its exit is not known.
    With [fs_helper] (a command, e.g. [["agentd"; "fs"]]), file reads and
    writes go through that command, run as [agent]'s user, so that we never touch
    the agent's files with our own rights (agentd's [fs] subcommand).

    [root] is canonicalized with [realpath] and opened through [fs], which
    must be the file system root ([Eio.Stdenv.fs]). Raises if [root] does not
    exist or is not a directory. The directory handle, terminal processes and
    their output readers belong to [sw]; processes are killed at the latest
    when it finishes. [output_limit] is the default number of output bytes a
    terminal keeps. *)

(** For tests only: a workspace whose terminals await their process with
    [await] and read their output with [read], in place of
    [Eio.Process.await] and [Eio.Flow.single_read] (which {!create} uses),
    so that a test can make either fail. *)
module For_tests : sig
  val create :
    await:(Eio_unix.Process.ty Eio.Resource.t -> Eio.Process.exit_status) ->
    read:(Eio.Flow.source_ty Eio.Resource.t -> Cstruct.t -> int) ->
    ?agent:agent ->
    ?fs_helper:string list ->
    sw:Eio.Switch.t ->
    fs:Eio.Fs.dir_ty Eio.Path.t ->
    mgr:_ Eio_unix.Process.mgr ->
    root:string ->
    output_limit:int ->
    unit ->
    t
end

val root : t -> string
(** The canonical absolute path of the root. *)

val resolve : t -> string -> (string, error) result
(** [resolve t path] is the absolute path that [path] names below the root, or
    [Error (Outside_workspace path)] if it leads elsewhere. This is the first, purely lexical,
    check described above; the file system is not consulted.

    A relative [path] is taken relative to the root, and an absolute one must
    start with {!root}. [.] and [..] are resolved on the string, and [..] may
    not climb above the root, even if a later segment would come back. The
    root itself is accepted. Symlinks are not resolved: the result can still
    be refused on access. *)

(** {1 Files} *)

val error_to_json : error -> Yojson.Safe.t
val error_of_json : Yojson.Safe.t -> error

val read_text_file :
  t ->
  path:string ->
  line:int option ->
  limit:int option ->
  (string, error) result
(** Reads the file at [path], checked as described above. With [line],
    output starts at that 1-based line; with [limit], at most that many lines
    are returned. The whole file is loaded into memory either way. *)

val write_text_file :
  t -> path:string -> content:string -> (unit, error) result
(** Writes [content] to the file at [path], checked as described above. The
    file is created with mode [0o644] or truncated, and missing parent
    directories are created with mode [0o755]. *)

(** {1 Terminals}

    A terminal is a background process with an output buffer. Its stdin is
    empty, and stdout and stderr are merged into one buffer. Terminals are
    identified by strings of the form ["term-N"].

    {!output}, {!kill} and {!release} only fail with [Unknown_terminal];
    {!wait_for_exit} also with [Terminal_failed].

    A terminal is in one of three states: running; exited, with its
    status; or failed, when its exit could not be awaited (the process is
    then killed, best effort, and how it ended is unknown). *)

val create_terminal :
  ?cgroup:string ->
  t ->
  command:string ->
  args:string list ->
  env:(string * string) list ->
  cwd:string option ->
  output_byte_limit:int option ->
  (string, error) result
(** Starts [command] with [args] and returns its terminal ID.

    @param env
      variables set on top of [agentd]'s own environment, replacing inherited
      variables with the same name.
    @param cwd
      the working directory, checked like any other path, and required to be
      an existing directory. Defaults to the root. Only this is checked: the
      command itself can access anything [agentd] can.
    @param output_byte_limit
      how many bytes of output to keep, at most the workspace's
      [output_limit] (its default; a larger or negative value is brought
      within 0 and that). Past the limit the oldest output is dropped and the
      buffer is marked truncated. The cut is at a byte boundary, so it may
      split a UTF-8 character.

    @param cgroup
      a cgroup directory to start the command in (its adapter's,
      ynjf6zhy), through [agent]'s [enter_cgroup] wrapper: [Invalid_argument]
      without an [agent] that has one. The wrapper runs as root until it
      becomes the agent: a kill in that window is refused (EPERM) and tried
      again for up to 1 s. A failure in the wrapper (the cgroup gone with
      its session, becoming the user, executing the command) is a terminal
      that exits 125, the reason in its output, a line starting
      ["agentd enter-cgroup: "], not a [Spawn_failed].

    Fails if [cwd] is refused or is not a directory, with
    [Command_not_found] if [command] is not found, and with [Spawn_failed]
    if it cannot be started for another reason. *)

val output :
  t -> terminal_id:string -> (string * bool * exit_status option, error) result
(** [(output, truncated, exit)]: the output kept so far, whether any was
    dropped, and the exit status: [None] while the process runs, its status
    once it exited, [Some Unknown] once it failed. Once the process exited,
    the output is complete, unless the reading of stdout or stderr failed:
    then [truncated] is true, and the output ends with one line per such
    stream, which the process did not write, in this form:
    ["
[agentd: reading the terminal's STREAM failed (WHY); what followed is missing]
"].
    That stream's pipe is closed, so a process still writing to it gets
    EPIPE or SIGPIPE. *)

val wait_for_exit :
  t -> terminal_id:string -> (exit_status, error) result
(** Suspends the calling fiber until the process exits, and returns its exit
    status. The exit is only reported once all its output has been read, so
    a following {!output} sees all of it. Once the terminal failed (its exit
    could not be awaited), returns [Error (Terminal_failed _)], whether it
    was waiting already or called later. It never returns [Ok Unknown]: the
    failure is its [Error]. *)

val kill : t -> terminal_id:string -> (unit, error) result
(** Sends [SIGKILL] to the process. The terminal stays, so its output and
    exit status can still be read. Does nothing if the process already
    exited. *)

val release : t -> terminal_id:string -> (unit, error) result
(** Kills the process if it is still running and forgets the terminal: later
    calls with this ID fail. Fibers already in {!wait_for_exit} still get the
    exit status. *)

val running_terminals : t -> int
(** The terminals whose process is still running: not exited, not failed,
    not released (pt6w50dr). *)

val close_all : clock:_ Eio.Time.clock -> t -> unit
(** Kills and forgets every terminal, then waits for those still running
    to exit, at most 5 s in all: so that the switch's end, which could not
    kill a terminal of another user (gsjee8gp), finds none. *)
