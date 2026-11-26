(* Log_text (900w69ht): what is escaped, what is kept, where it is cut,
   and the reporter that escapes every message. *)

let check what expected got = Alcotest.(check string) what expected got

let test_escaped () =
  check "C0, ESC, BEL, DEL" "a\\x1b[31mb\\x07c\\x7fd" (Log_text.escape "a\027[31mb\007c\127d");
  check "newline and CR: no forged second line" "one\\x0atwo\\x0d" (Log_text.escape "one\ntwo\r");
  check "a C1 control (CSI, U+009B)" "x\\u{009b}y" (Log_text.escape "x\xc2\x9by");
  check "a lone continuation byte" "a\\x80b" (Log_text.escape "a\x80b");
  check "a lone 0x9b (CSI to a terminal not in UTF-8)" "\\x9b[2J" (Log_text.escape "\x9b[2J");
  check "a truncated sequence" "\\xe2\\x80" (Log_text.escape "\xe2\x80");
  check "a right-to-left override (U+202E)" "\\u{202e}evil" (Log_text.escape "\xe2\x80\xaeevil");
  check "an isolate (U+2066)" "\\u{2066}x" (Log_text.escape "\xe2\x81\xa6x");
  check "line and paragraph separators" "\\u{2028}\\u{2029}" (Log_text.escape "\xe2\x80\xa8\xe2\x80\xa9");
  check "the bidi marks (ALM, LRM, RLM)" "\\u{061c}\\u{200e}\\u{200f}" (Log_text.escape "\xd8\x9c\xe2\x80\x8e\xe2\x80\x8f")

let test_kept () =
  check "printable ASCII, the backslash too" {|GET /a\b?c=d "e"|} (Log_text.escape {|GET /a\b?c=d "e"|});
  check "UTF-8 text" "café, 日本語, ✓" (Log_text.escape "café, 日本語, ✓");
  check "tab is a control too" "a\\x09b" (Log_text.escape "a\tb")

let test_bound () =
  check "short: untouched" "abc" (Log_text.shown "abc");
  check "cut at the bound, with the length" "abc... (5 bytes)" (Log_text.shown ~max:3 "abcde");
  (* "é" is 2 bytes: a bound of 4 falls inside it; the cut is before it. *)
  check "never inside a character" "abc... (5 bytes)" (Log_text.shown ~max:4 "abcé");
  check "a character ending at the bound is kept" "abcé" (Log_text.shown ~max:5 "abcé");
  check "the bound is on the input, escaping counted apart" "\\x1b\\x1b... (3 bytes)" (Log_text.shown ~max:2 "\027\027\027");
  Alcotest.(check bool) "200 by default" true (String.length (Log_text.shown (String.make 5000 'x')) < 230)

let capture f =
  let b = Buffer.create 256 in
  let dst = Format.formatter_of_buffer b in
  f dst;
  Format.pp_print_flush dst ();
  Buffer.contents b

let test_reporter () =
  Logs.set_level (Some Logs.Info);
  let with_reporter r f =
    let old = Logs.reporter () in
    Logs.set_reporter r;
    Fun.protect ~finally:(fun () -> Logs.set_reporter old) f
  in
  let plain dst =
    Logs.info (fun m -> m "plain %d" 1);
    Logs.warn (fun m -> m "a warning")
  in
  let fmt = capture (fun dst -> with_reporter (Logs_fmt.reporter ~dst ()) (fun () -> plain dst)) in
  let ours = capture (fun dst -> with_reporter (Log_text.reporter ~dst ()) (fun () -> plain dst)) in
  check "the same lines as Logs_fmt's for our own messages" fmt ours;
  let raw =
    capture (fun dst ->
        with_reporter (Log_text.reporter ~dst ()) (fun () ->
            (* A call that forgot Log_text.shown: still escaped. *)
            Logs.warn (fun m -> m "got %s" "\027]0;TITLE\007\nx: [ERROR] forged")))
  in
  let exe = Filename.basename Sys.argv.(0) in
  (* Break hints in a message longer than Format's default margin: a
     space each, as one line, not newlines turned into \x0a. *)
  let words = List.init 30 (fun i -> Printf.sprintf "word%02d" i) in
  let long =
    capture (fun dst ->
        with_reporter (Log_text.reporter ~dst ()) (fun () ->
            Logs.info (fun m -> m "@[<hov>%a@]" Format.(pp_print_list ~pp_sep:pp_print_space pp_print_string) words)))
  in
  check "break hints are spaces, past the margin" (exe ^ ": [INFO] " ^ String.concat " " words ^ "\n") long;
  let lines =
    capture (fun dst ->
        with_reporter (Log_text.reporter ~dst ()) (fun () -> Logs.info (fun m -> m "one@\ntwo")))
  in
  check "a real newline: one line, \\x0a" (exe ^ ": [INFO] one\\x0atwo\n") lines;
  check "an unescaped call, escaped by the reporter"
    (exe ^ ": [WARNING] got \\x1b]0;TITLE\\x07\\x0ax: [ERROR] forged\n") raw

let () =
  Alcotest.run "log_text"
    [
      ( "log_text",
        [
          Alcotest.test_case "escaped" `Quick test_escaped;
          Alcotest.test_case "kept" `Quick test_kept;
          Alcotest.test_case "bounded" `Quick test_bound;
          Alcotest.test_case "the reporter" `Quick test_reporter;
        ] );
    ]
