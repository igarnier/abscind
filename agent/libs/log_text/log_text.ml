(* See log_text.mli. *)

let refused u =
  let c = Uchar.to_int u in
  c < 0x20 || c = 0x7f
  || (c >= 0x80 && c <= 0x9f)
  || c = 0x2028 || c = 0x2029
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
   inner reporter's format is kept exactly. *)
let escaping (inner : Logs.reporter) =
  let report src level ~over k msgf =
    msgf @@ fun ?header ?tags fmt ->
    Format.kasprintf
      (fun msg -> inner.Logs.report src level ~over k (fun m -> m ?header ?tags "%s" (escape msg)))
      fmt
  in
  { Logs.report }

let reporter ?dst () = escaping (Logs_fmt.reporter ?dst ())
