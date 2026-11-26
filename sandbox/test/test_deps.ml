(* Every library our dune files use is either ours, the compiler's, or
   from a package declared with its version in agent/deps/packages or
   sandbox/deps/packages (B3): a library that came in only through another
   package would change version, or vanish, when that package does.

   It reads the dune files themselves (a copy of agent/ and sandbox/ in
   _build, see ./dune): no git, no nested dune, so it runs wherever
   `dune test` does. Fails naming what is missing.

   It covers the `libraries` fields only. Libraries can also come in
   through `(preprocess (pps …))` or a `(select …)` form; neither occurs in
   these projects today, so the test fails, saying so, on the first one
   that does, rather than miss what it uses. *)

(* Not packages: the compiler's own libraries. Short on purpose. *)
let compiler_libraries = [ "unix"; "threads"; "str"; "dynlink"; "compiler-libs" ]

(* --- A small reader for dune files: atoms, strings, lists, comments. *)

type sexp = Atom of string | List of sexp list

let parse text =
  let n = String.length text in
  let rec skip i =
    if i >= n then i
    else
      match text.[i] with
      | ' ' | '\t' | '\n' | '\r' -> skip (i + 1)
      | ';' -> (
          match String.index_from_opt text i '\n' with Some j -> skip (j + 1) | None -> n)
      | _ -> i
  in
  let rec value i =
    let i = skip i in
    if i >= n then failwith "unexpected end"
    else
      match text.[i] with
      | '(' -> items (i + 1) []
      | ')' -> failwith "unexpected )"
      | '"' ->
          let b = Buffer.create 16 in
          let rec str j =
            if j >= n then failwith "unterminated string"
            else
              match text.[j] with
              | '"' -> (Atom (Buffer.contents b), j + 1)
              | '\\' when j + 1 < n ->
                  Buffer.add_char b text.[j + 1];
                  str (j + 2)
              | c ->
                  Buffer.add_char b c;
                  str (j + 1)
          in
          str (i + 1)
      | _ ->
          let j = ref i in
          while !j < n && not (String.contains " \t\n\r();\"" text.[!j]) do incr j done;
          (Atom (String.sub text i (!j - i)), !j)
  and items i acc =
    let i = skip i in
    if i >= n then failwith "unterminated list"
    else if text.[i] = ')' then (List (List.rev acc), i + 1)
    else
      let v, i = value i in
      items i (v :: acc)
  in
  let rec all i acc =
    let i = skip i in
    if i >= n then List.rev acc
    else
      let v, i = value i in
      all i (v :: acc)
  in
  all 0 []

(* --- What the dune files define and use. *)

let rec dune_files dir =
  Sys.readdir dir |> Array.to_list |> List.sort compare
  |> List.concat_map (fun e ->
         let p = Filename.concat dir e in
         if e <> "" && (e.[0] = '_' || e.[0] = '.') then []
         else if Sys.is_directory p then dune_files p
         else if e = "dune" then [ p ]
         else [])

let top name = match String.index_opt name '.' with Some i -> String.sub name 0 i | None -> name

(* The libraries a stanza defines (its name and public name), and those
   it uses, top-level names only ("lwt.unix" is lwt's). *)
(* Forms this test does not read: met in a dune file, it fails. *)
let unread = ref []

let rec scan (defined, used) = function
  | List (Atom (("preprocess" | "select") as form) :: _) ->
      unread := form :: !unread;
      (defined, used)
  | List (Atom "library" :: fields) ->
      let defined =
        List.fold_left
          (fun d -> function
            | List [ Atom ("name" | "public_name"); Atom n ] -> top n :: d
            | _ -> d)
          defined fields
      in
      List.fold_left scan (defined, used) fields
  | List (Atom "libraries" :: libs) ->
      let used =
        List.fold_left
          (fun u -> function
            | Atom l when l <> "" && l.[0] <> '%' -> top l :: u
            | _ -> u)
          used libs
      in
      (defined, used)
  | List l -> List.fold_left scan (defined, used) l
  | Atom _ -> (defined, used)

let declared file =
  In_channel.with_open_text file In_channel.input_lines
  |> List.filter_map (fun line ->
         let line = match String.index_opt line '#' with Some i -> String.sub line 0 i | None -> line in
         match String.trim line with "" -> None | p -> Some (top p))

let () =
  let root = "../.." in
  let files = dune_files (Filename.concat root "agent") @ dune_files (Filename.concat root "sandbox") in
  if List.length files < 10 then (
    Printf.eprintf "FAIL: only %d dune files found under %s: not the source tree?\n" (List.length files) root;
    exit 1);
  let defined, used =
    List.fold_left
      (fun acc f ->
        match parse (In_channel.with_open_text f In_channel.input_all) with
        | sexps -> List.fold_left scan acc sexps
        | exception Failure e ->
            Printf.eprintf "FAIL: %s: %s\n" f e;
            exit 1)
      ([], []) files
  in
  (match List.sort_uniq compare !unread with
  | [] -> ()
  | forms ->
      Printf.eprintf
        "FAIL: a dune file has %s, which this test does not read (it covers `libraries` only): teach it to\n"
        (String.concat " and " (List.map (fun f -> "(" ^ f ^ " …)") forms));
      exit 1);
  let packages =
    declared (Filename.concat root "agent/deps/packages") @ declared (Filename.concat root "sandbox/deps/packages")
  in
  let missing =
    List.sort_uniq compare used
    |> List.filter (fun l -> not (List.mem l defined || List.mem l compiler_libraries || List.mem l packages))
  in
  match missing with
  | [] ->
      Printf.printf "ok: %d dune files, %d external libraries used, all declared\n" (List.length files)
        (List.length (List.filter (fun l -> not (List.mem l defined)) (List.sort_uniq compare used)))
  | l ->
      Printf.eprintf
        "FAIL: used in dune files but declared in neither agent/deps/packages nor sandbox/deps/packages: %s\n\
         (add each with its version, as resolved at agent/deps/opam-repository's commit)\n"
        (String.concat ", " l);
      exit 1
