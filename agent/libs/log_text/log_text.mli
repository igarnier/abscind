(** Text that came from outside (a request, an agent's output) made safe
    to log: nothing in it can act on a terminal or a reader, or make a
    line that is not the logger's look like one (900w69ht).

    The text is decoded as UTF-8. A character is kept unless it is a C0
    control (newline included), DEL, a C1 control (U+0080-U+009F), a line
    or paragraph separator (U+2028, U+2029), or a bidirectional override
    or isolate (U+202A-U+202E, U+2066-U+2069): those are written [\xNN]
    (C0, DEL) or [\u{NNNN}]. A byte that is not part of valid UTF-8 is
    written [\xNN]. The backslash itself is not escaped: the output is for
    reading, not reversible ([\x1b] may have been sent as such). *)

val escape : string -> string
(** All of it, escaped. *)

val shown : ?max:int -> string -> string
(** Escaped and bounded: at most [max] bytes of the input (default 200),
    cut between characters, never inside one, then
    ["... (N bytes)"] with the input's length. *)

val escaping : Logs.reporter -> Logs.reporter
(** [escaping r] reports as [r] does, each message first put through
    {!escape}, whoever wrote it: no control character reaches the log
    from Logs. *)

val reporter : ?dst:Format.formatter -> unit -> Logs.reporter
(** [escaping (Logs_fmt.reporter ?dst ())]: the same lines as
    [Logs_fmt]'s, escaped. *)
