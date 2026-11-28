(** Which processes in a sandbox are the agent's work (pt6w50dr): the pure
    part of agentd's [status] answer, apart from the reading of /proc so
    that every rule has a test.

    Each pid falls into exactly one {!cls}, by {!class_of}:
    - {!Excluded}: the container's and its clients' machinery: PID 1,
      agentd and its ancestors, and each client connected to agentd's
      socket and its ancestors (whatever [podman exec] put above it,
      [timeout] included): the status read itself, and a host's attach,
      which lasts as long as the host is connected;
    - {!Not_running}: a zombie, which cannot write;
    - {!Resident}: the adapter agentd spawned, or a process whose name is
      on the agent's helper list and whose every ancestor up to the
      adapter is resident;
    - {!Foreign}: everything else, a pid that could not be read included.

    Ancestors are followed by ppid while the parent is a pid read in the
    same scan; a ppid of 0 (a process [podman exec] started: its parent is
    outside the container's pid namespace) or one not read ends the chain.

    Identity is by name (argv[0]'s basename, else [comm]), never by
    executable: agentd cannot read the agent's [/proc/PID/exe] (another
    uid, no CAP_SYS_PTRACE). *)

type proc = { pid : int; ppid : int; zombie : bool; name : string }

(** A pid as read from /proc: its fields, or nothing (gone between the
    listing and the read, or unreadable). *)
type entry = Read of proc | Unreadable of int

val pid_of : entry -> int

type cls = Excluded | Not_running | Resident | Foreign

type roles = {
  self : int;  (** agentd's own pid. *)
  clients : int list;
      (** The pids of the clients connected to agentd's socket (SO_PEERCRED).
          Excluding them, and their ancestors, is safe because the agent
          cannot connect to that socket: its directory is agentd's, 0700.
          A process that could would exclude itself and its ancestors. *)
  adapter : int option;
      (** The adapter agentd spawned, while it runs; [None] once it has
          exited, when its pid may be another process's. *)
  helpers : string list;  (** The agent's resident names besides the adapter. *)
}

val class_of : roles -> entry list -> entry -> cls
(** [class_of roles scan]: the classifier for [scan], every entry read in
    the same scan (for ancestors); the excluded chains are computed once. *)

type verdict =
  | Settled of entry list  (** The foreign entries. *)
  | Unsettled  (** New pids appeared on every rescan: cannot tell. *)

val scan : ?attempts:int -> roles -> list:(unit -> int list) -> read:(int -> entry) -> verdict
(** Lists the pids, reads each, lists again; when the second listing has a
    pid the first had not, scans again, [attempts] times in all (default
    3), then gives {!Unsettled}. A pid in the first listing only exited
    meanwhile: it was read (or found gone, and so counted). *)

val name_of_cmdline : cmdline:string -> comm:string -> string
(** argv[0]'s basename from [/proc/PID/cmdline]'s NUL-separated text, or
    [comm] when it is empty (a kernel thread, or a process that cleared
    it). *)

val parse_stat : string -> (int * char * string) option
(** [/proc/PID/stat]'s ppid, state and comm. The comm is between the first
    '(' and the last ')', since it may hold either. *)
