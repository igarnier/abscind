(** The sandbox's own cgroups (cgroup v2), for the agent's processes
    (5czy1k4d). Control mounts the sandbox's cgroup writable
    ([--security-opt unmask=/sys/fs/cgroup]); in its namespace that cgroup
    is the root, [/sys/fs/cgroup].

    What they are for, and what not:
    - [agent/], made by agentd, is the boundary: every adapter process
      starts inside [agent/adapter] (agentd's wrapper, [enter-cgroup]), so
      everything the agent runs is under [agent/], and no process of the
      agent can leave it, having no write access to the root's
      [cgroup.procs]. Killing [agent/] ends all of it, a process that
      left its process group included.
    - A session's directory under [agent/], made by the Claude adapter, is a
      cleanup, not a boundary: a tool running as the agent has the
      adapter's rights, so it can make [agent/x] and move itself there. It
      then lives until [agent/] is killed.
    - Resource limits are not these: the sandbox's memory and process
      limits are set by Podman on the cgroup that encloses the sandbox's,
      outside its namespace, and hold whatever is written here.

    Paths are directories of the cgroup file system; every function is a
    plain system call or two, without Eio, so that it may run before Eio
    starts or between fork and exec. *)

val root : string
(** ["/sys/fs/cgroup"]. *)

val available : ?self_cgroup:string -> string -> (unit, string) result
(** [available dir]: whether this process may manage cgroups under [dir]:
    it is at the root of its cgroup namespace ([/proc/self/cgroup] is
    ["0::/"], or [self_cgroup]'s contents when given, for tests) and [dir]
    is writable. [Error]: why not. *)

val make : string -> (unit, [ `Exists | `Failed of string ]) result
(** Makes the directory, mode 0755 whatever the umask. [`Exists] when it
    does. On [`Failed], the directory may be left (made, but its mode not
    set): agentd's adapter numbers only grow, so a later one never meets
    it, and the adapter's cleanup removes it. *)

val enter : string -> (unit, string) result
(** Moves the calling process, all its threads, into the cgroup. *)

val kill : string -> (unit, string) result
(** Kills every process in the cgroup and below it ([cgroup.kill]). *)

val populated : string -> (bool, string) result
(** Whether a process is in the cgroup or below it ([cgroup.events]). *)

val wait_empty : sleep:(float -> unit) -> timeout:float -> string -> bool
(** Waits until the cgroup is not {!populated}, polling every 20 ms with
    [sleep], at most [timeout] seconds: [false] if it still is then, or
    could not be read. *)

val remove : string -> (unit, string) result
(** Removes the cgroup's directory, which must hold no process and no
    other cgroup. Absent: [Ok]. *)

val children : string -> (string list, string) result
(** The cgroups directly under this one, as paths, sorted. *)

val clean_below : string -> (unit, string list) result
(** Removes every cgroup under [dir], never [dir] itself, deepest first,
    once they hold no process (kill them before). Each directory of the
    caller's own is first made u+rwx, so that one it made unreadable is
    still emptied. Every one is tried; the failures, in order, are the
    answer. What agentd's [cgroup-clean] runs as the agent: the cgroups
    below an adapter's are the agent's own, which agentd, root without
    CAP_DAC_OVERRIDE, cannot remove. *)

val limit : string -> descendants:int -> depth:int -> (unit, string) result
(** Bounds the cgroups that may be made below this one: their number
    ([cgroup.max.descendants]) and depth ([cgroup.max.depth]). *)

val grant : gid:int -> string list -> (unit, string) result
(** Gives the group [gid] write access to these files and directories
    (chgrp, then g+w): the caller must own them and be in that group. *)
