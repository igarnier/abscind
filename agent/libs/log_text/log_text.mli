(** Text that came from outside (a request, an agent's output) made safe
    to log: nothing in it can act on a terminal or a reader, or make a
    line that is not the logger's look like one (900w69ht).

    The text is decoded as UTF-8. A character is kept unless it is a C0
    control (newline included), DEL, a C1 control (U+0080-U+009F), a line
    or paragraph separator (U+2028, U+2029), or one of the twelve
    Bidi_Control characters (U+061C, U+200E, U+200F, U+202A-U+202E,
    U+2066-U+2069): those are written [\xNN] (C0, DEL) or [\u{NNNN}]. A byte that is not part of valid UTF-8 is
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
    from Logs. It escapes and does not bound: the bound belongs where the
    outside text is logged ({!shown}), and a site that forgets it logs all
    of it, escaped.

    A message is formatted with no margin: Format's break hints are spaces.
    A message that really has several lines (a backtrace, a command's
    multi-line error) comes out as one line, its newlines as [\x0a]: one
    log line per call, so that none can pass for another's. *)

val reporter : ?dst:Format.formatter -> unit -> Logs.reporter
(** [escaping (Logs_fmt.reporter ?dst ())]: the same lines as
    [Logs_fmt]'s, escaped. *)
