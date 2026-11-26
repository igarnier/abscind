(* See log_text.mli. *)

(* C0, DEL, C1; the line and paragraph separators; and the twelve
   characters with the Bidi_Control property (the marks U+061C, U+200E,
   U+200F; the embeddings and overrides U+202A-202E; the isolates
   U+2066-2069), which reorder how a line reads. *)
let refused u =
  let c = Uchar.to_int u in
  c < 0x20 || c = 0x7f
  || (c >= 0x80 && c <= 0x9f)
  || c = 0x2028 || c = 0x2029
  || c = 0x061c || c = 0x200e || c = 0x200f
  || (c >= 0x202a && c <= 0x202e)
  || (c >= 0x2066 && c <= 0x2069)

(* [s] from [i] up to [stop], escaped into [b]; the offset reached, which
   is [stop] unless the character there would cross it (then that
   character is left out whole). *)
let add b s ~stop =
  let rec go i =
    if i >= stop then i
    else
      let d = String.get_utf_8_uchar s i in
      let n = Uchar.utf_decode_length d in
      if not (Uchar.utf_decode_is_valid d) then (
        Printf.bprintf b "\\x%02x" (Char.code s.[i]);
        go (i + 1))
      else if i + n > stop then i
      else
        let u = Uchar.utf_decode_uchar d in
        let c = Uchar.to_int u in
        if refused u then (if c < 0x80 then Printf.bprintf b "\\x%02x" c else Printf.bprintf b "\\u{%04x}" c)
        else Buffer.add_string b (String.sub s i n);
        go (i + n)
  in
  go 0

let escape s =
  let b = Buffer.create (String.length s) in
  ignore (add b s ~stop:(String.length s));
  Buffer.contents b

let shown ?(max = 200) s =
  let n = String.length s in
  let b = Buffer.create (min n max + 16) in
  let reached = add b s ~stop:(min n max) in
  if reached < n then Printf.bprintf b "... (%d bytes)" n;
  Buffer.contents b

(* The message formatted, escaped, and handed on as plain text: the
   inner reporter's format is kept exactly. Formatted with the margin out
   of reach, so that a break hint (@ , @,) is a space, never a newline that
   would then show as \x0a; a newline the message really has (@\n, a
   backtrace) does, as one line. *)
let escaping (inner : Logs.reporter) =
  let report src level ~over k msgf =
    msgf @@ fun ?header ?tags fmt ->
    let b = Buffer.create 128 in
    let ppf = Format.formatter_of_buffer b in
    Format.pp_set_margin ppf max_int;
    Format.kfprintf
      (fun ppf ->
        Format.pp_print_flush ppf ();
        inner.Logs.report src level ~over k (fun m -> m ?header ?tags "%s" (escape (Buffer.contents b))))
      ppf fmt
  in
  { Logs.report }

let reporter ?dst () = escaping (Logs_fmt.reporter ?dst ())
