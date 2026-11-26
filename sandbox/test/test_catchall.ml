(* No exception handler swallows Eio's cancellation (C6).

   A fiber that is cancelled gets Eio.Cancel.Cancelled at a suspension
   point. A handler that catches every exception and carries on turns that
   into an ordinary failure: the fiber logs or answers something wrong,
   and goes on, until its next suspension raises it again, or never, if it
   does not suspend. So in every [try ... with] handler and every
   [match ... with exception] case, an unguarded case that catches any
   exception ([_], a variable, an alias or an or-pattern holding one) must
   either come after a case for Cancelled alone that re-raises it, or
   re-raise its own exception on every path of its body. A case that names
   Cancelled must be Cancelled alone, and re-raise it.

   The Cancelled case is required even where it cannot fire (a cleanup
   that never suspends, a signal or a close): one rule everywhere, rather
   than an exemption someone would reach for at a site that can suspend.

   A guarded catch-all ([| e when ... ->]) is exempt on the ground that its
   guard is false for Cancelled, which this test cannot know: the known
   ones are listed below by file and guard, so that a new one fails until
   someone has looked at it.

   Out of scope:
   - sandbox/bin and sandbox/current_podman: OCurrent's, on Lwt, where
     the same flaw would be Lwt.Canceled and the rule another;
   - Eio.Exn.Multiple: Eio reports a cancellation as Cancelled itself; a
     Multiple gathers the failures of several fibers, and a catch-all that
     swallows one is a question of failures, not of cancellation.

   It walks a copy of agent/ and sandbox/ (see ./dune) and parses each
   .ml with the compiler's own parser (compiler-libs): it follows the
   compiler's parse tree, so an OCaml upgrade may need a touch here. *)

open Parsetree

(* --- The rule, on one parsed source ------------------------------------- *)

let rec strip p =
  match p.ppat_desc with Ppat_constraint (p, _) -> strip p | _ -> p

let rec catches_all p =
  match (strip p).ppat_desc with
  | Ppat_any | Ppat_var _ -> true
  | Ppat_alias (p, _) -> catches_all p
  | Ppat_or (a, b) -> catches_all a || catches_all b
  | _ -> false

let is_cancelled_constructor p =
  match (strip p).ppat_desc with
  | Ppat_construct ({ txt; _ }, _) -> (
      match List.rev (Longident.flatten txt) with "Cancelled" :: _ -> true | _ -> false)
  | _ -> false

let rec names_cancelled p =
  is_cancelled_constructor p
  ||
  match (strip p).ppat_desc with
  | Ppat_alias (p, _) -> names_cancelled p
  | Ppat_or (a, b) -> names_cancelled a || names_cancelled b
  | _ -> false

(* The variable a pattern binds the whole exception to, if any. *)
let bound p =
  match (strip p).ppat_desc with Ppat_var { txt; _ } | Ppat_alias (_, { txt; _ }) -> Some txt | _ -> None

(* [e] raises the exception [x] on every path. By name: [let x = Exit in
   raise x] passes too, a known limit, not worth the code. *)
let rec always_raises x e =
  match e.pexp_desc with
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt; _ }; _ }, args) -> (
      let raiser =
        match Longident.flatten txt with
        | [ ("raise" | "raise_notrace") ] | [ "Stdlib"; ("raise" | "raise_notrace") ] -> true
        | [ "Printexc"; "raise_with_backtrace" ] -> true
        | _ -> false
      in
      match args with
      | (_, { pexp_desc = Pexp_ident { txt = Longident.Lident v; _ }; _ }) :: _ -> raiser && v = x
      | _ -> false)
  | Pexp_sequence (_, b) | Pexp_let (_, _, b) | Pexp_open (_, b) | Pexp_letmodule (_, _, b) | Pexp_constraint (b, _)
    ->
      always_raises x b
  | Pexp_ifthenelse (_, a, Some b) -> always_raises x a && always_raises x b
  (* A match raises when every case does, its exception cases included. *)
  | Pexp_match (_, cases) when cases <> [] -> List.for_all (fun c -> always_raises x c.pc_rhs) cases
  (* A try, when its body does, and every case of its handler. *)
  | Pexp_try (body, cases) -> always_raises x body && List.for_all (fun c -> always_raises x c.pc_rhs) cases
  | _ -> false

(* A case for Cancelled alone that re-raises it. *)
let reraises_cancelled c p =
  match (strip p).ppat_desc with
  | Ppat_alias (q, { txt; _ }) when is_cancelled_constructor q -> c.pc_guard = None && always_raises txt c.pc_rhs
  | _ -> false

type finding = { line : int; what : string }

(* A guard as printed, without parentheses or spaces: how Pprintast
   parenthesises may change between versions. *)
let normalize g = String.concat "" (String.split_on_char ' ' g) |> String.map (function '(' | ')' -> ' ' | c -> c)
                  |> String.split_on_char ' ' |> String.concat ""

(* The handler's cases, in order, each with its exception pattern. *)
let check_handler ~guard_known cases =
  let rec go before acc = function
    | [] -> List.rev acc
    | (p, c) :: rest ->
        let line = c.pc_lhs.ppat_loc.loc_start.pos_lnum in
        let acc =
          if names_cancelled p && not (reraises_cancelled c p) then
            { line; what = "a case naming Cancelled that is not Cancelled alone re-raised" } :: acc
          else if not (catches_all p) then acc
          else if before then acc
          else
            match c.pc_guard with
            | Some g ->
                if guard_known (normalize (Pprintast.string_of_expression g)) then acc
                else { line; what = "a guarded catch-all not in the known list" } :: acc
            | None ->
                let self = match bound p with Some x -> always_raises x c.pc_rhs | None -> false in
                if before || self then acc else { line; what = "a catch-all that swallows Cancelled" } :: acc
        in
        go (before || reraises_cancelled c p) acc rest
  in
  go false [] cases

let check ~guard_known ast =
  let found = ref [] in
  let iterator =
    let open Ast_iterator in
    let expr self e =
      (match e.pexp_desc with
      | Pexp_try (_, cases) -> found := !found @ check_handler ~guard_known (List.map (fun c -> (c.pc_lhs, c)) cases)
      | Pexp_match (_, cases) ->
          (* Exception patterns, also inside an or-pattern
             ([| None | exception _ ->]): each is a case of the handler. *)
          let rec exceptions p =
            match p.ppat_desc with
            | Ppat_exception p -> [ p ]
            | Ppat_or (a, b) -> exceptions a @ exceptions b
            | _ -> []
          in
          found :=
            !found
            @ check_handler ~guard_known
                (List.concat_map (fun c -> List.map (fun p -> (p, c)) (exceptions c.pc_lhs)) cases)
      | _ -> ());
      default_iterator.expr self e
    in
    { default_iterator with expr }
  in
  iterator.structure iterator ast;
  !found

let parse_string text = Parse.implementation (Lexing.from_string text)

(* --- The rule on small sources: each with its verdict ---------------------- *)

let fixtures =
  [
    ("a bare _", "let f g = try g () with _ -> ()", 1);
    ("a variable", "let f g = try g () with e -> prerr_endline (Printexc.to_string e)", 1);
    ("an alias", "let f g = try g () with (Not_found | Exit) as e -> ignore e | (_ as e) -> ignore e", 1);
    ("an or-pattern holding a catch-all", "let f g = try g () with Not_found | _ -> ()", 1);
    ("| exception _ in a match", "let f g = match g () with x -> x | exception _ -> 0", 1);
    ("a guarded catch-all", "let f g = try g () with e when e <> Exit -> ()", 1);
    ( "a guarded catch-all after Cancelled re-raised",
      "let f g = try g () with Eio.Cancel.Cancelled _ as e -> raise e | e when e <> Exit -> ()",
      0 );
    ( "Cancelled after the catch-all",
      "let f g = try g () with _ -> () | Eio.Cancel.Cancelled _ as e -> raise e",
      1 );
    ( "Cancelled in an or-pattern, swallowed",
      "let f g = try g () with Eio.Cancel.Cancelled _ | End_of_file -> () | _ -> ()",
      2 );
    ("Cancelled caught, not re-raised", "let f g = try g () with Eio.Cancel.Cancelled _ -> ()", 1);
    ("Cancelled re-raised, then a catch-all", "let f g = try g () with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ()", 0);
    ( "in a match's exception cases",
      "let f g = match g () with x -> x | exception (Eio.Cancel.Cancelled _ as e) -> raise e | exception _ -> 0",
      0 );
    ( "Cancelled re-raised after some work",
      "let f g = try g () with Eio.Cancel.Cancelled _ as e -> prerr_endline \"x\"; raise e | e -> ignore e",
      0 );
    ("a catch-all that re-raises its own", "let f g t = try g () with exn -> t := true; raise exn", 0);
    ("re-raising on one path only", "let f g b = try g () with exn -> if b then raise exn else ()", 1);
    ("re-raising another exception", "let f g = try g () with exn -> ignore exn; raise Exit", 1);
    ("no catch-all", "let f g = try g () with Not_found | End_of_file -> ()", 0);
    ( "re-raising only from a try's handler",
      "let f g h = try g () with exn -> (try h () with Not_found -> raise exn)",
      1 );
    ( "re-raising from a try's body and its handler",
      "let f g h = try g () with exn -> (try h (); raise exn with Not_found -> raise exn)",
      0 );
    ("an exception or-pattern holding a catch-all", "let f g = match g () with x -> x | exception Not_found | exception _ -> 0", 1);
    ("a value or an exception, one case", "let f g = match g () with None | exception _ -> 0 | Some x -> x", 1);
    ( "a value or an exception, after Cancelled",
      "let f g = match g () with exception (Eio.Cancel.Cancelled _ as e) -> raise e | None | exception _ -> 0 | Some x -> x",
      0 );
    ("a nested handler", "let f g = try (try g () with _ -> ()) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ()", 1);
  ]

let rule () =
  List.iter
    (fun (name, text, expected) ->
      let found = check ~guard_known:(fun _ -> false) (parse_string text) in
      Alcotest.(check int) name expected (List.length found))
    fixtures

(* --- The rule on the tree ------------------------------------------------- *)

(* Guarded catch-alls looked at: their guard is false for Cancelled. *)
let known_guards = [ ("agent/libs/egress_proxy/egress_proxy.ml", "tls_error e <> None") ]

let skipped = [ "sandbox/bin"; "sandbox/current_podman" ]

let rec ml_files root dir =
  Sys.readdir (Filename.concat root dir)
  |> Array.to_list |> List.sort compare
  |> List.concat_map (fun e ->
         let rel = Filename.concat dir e in
         if e = "" || e.[0] = '_' || e.[0] = '.' || List.mem rel skipped then []
         else if Sys.is_directory (Filename.concat root rel) then ml_files root rel
         else if Filename.check_suffix e ".ml" then [ rel ]
         else [])

let tree () =
  let root = "../.." in
  let files = ml_files root "agent" @ ml_files root "sandbox" in
  if List.length files < 40 then Alcotest.failf "only %d .ml files under %s: not the source tree?" (List.length files) root;
  let findings =
    List.concat_map
      (fun rel ->
        let text = In_channel.with_open_bin (Filename.concat root rel) In_channel.input_all in
        let guard_known g = List.exists (fun (f, known) -> f = rel && normalize known = g) known_guards in
        match parse_string text with
        | ast -> List.map (fun f -> Printf.sprintf "%s:%d: %s" rel f.line f.what) (check ~guard_known ast)
        | exception ((Syntaxerr.Error _ | Lexer.Error _) as e) ->
            [ Printf.sprintf "%s: not parsed: %s" rel (Printexc.to_string e) ])
      files
  in
  if findings <> [] then Alcotest.failf "%d handlers:\n%s" (List.length findings) (String.concat "\n" findings)

let () =
  Alcotest.run "catchall"
    [
      ( "cancellation",
        [ Alcotest.test_case "the rule, on fixtures" `Quick rule; Alcotest.test_case "the tree" `Quick tree ] );
    ]
