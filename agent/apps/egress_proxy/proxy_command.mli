(** The egress proxy's command line: the program {!Abscind_proxy}, and, for
    controls from before it, [agentd egress-proxy]. *)

val doc : string

val term : ready:string -> unit Cmdliner.Term.t
(** Serves until killed. [ready] is the line printed on stdout once it
    listens, which control waits for; the facts for control
    ([ABSCIND_PROBLEM {…}]) follow there, and the log is on stderr. *)
