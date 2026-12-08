(* Claude_stream's pure parts: a tool call's title, cut between characters
   (qtdz569z). *)

let title command = Claude_stream.tool_title "Bash" (`Assoc [ ("command", `String command) ])

let check name command expected =
  let t = title command in
  Alcotest.(check bool) (name ^ ": valid UTF-8") true (String.is_valid_utf_8 t);
  Alcotest.(check string) name expected t

let a n = String.make n 'a'

let cut () =
  check "120 bytes: whole" (a 120) (a 120);
  check "121 bytes: cut" (a 121) (a 119 ^ "…");
  check "120 bytes ending in a character of two" (a 118 ^ "é") (a 118 ^ "é");
  (* The 119th byte is the first of a character of 2, 3 or 4 bytes. *)
  List.iter
    (fun c -> check ("across the limit: " ^ c) (a 118 ^ c ^ a 10) (a 118 ^ "…"))
    [ "é"; "€"; "😀" ];
  (* Its last byte is the 119th: kept. *)
  check "a character that ends at the limit" (a 117 ^ "é" ^ a 10) (a 117 ^ "é…");
  check "a character that begins well before it" (a 116 ^ "😀" ^ a 10) (a 116 ^ "…")

let () = Alcotest.run "claude-stream" [ ("tool_title", [ Alcotest.test_case "cut between characters" `Quick cut ]) ]
