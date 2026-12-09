(* An agent's models: a page of an Anthropic-style list, and the merge
   after the aliases. *)

let page s = Models.page_of_json (Yojson.Safe.from_string s)
let ids l = List.map (fun (m : Models.model) -> m.id) l

let pages () =
  (match
     page
       {|{"data": [{"id": "claude-opus-5-5", "display_name": "Claude Opus 5.5"}, {"id": "claude-x"},
                   {"id": 3}, {"id": "bad\u0001id"}], "has_more": true, "last_id": "claude-x"}|}
   with
  | Ok (models, next) ->
      Alcotest.(check (list string)) "ids, bad ones skipped" [ "claude-opus-5-5"; "claude-x" ] (ids models);
      Alcotest.(check (list string)) "names, the id when none" [ "Claude Opus 5.5"; "claude-x" ]
        (List.map (fun (m : Models.model) -> m.name) models);
      Alcotest.(check (option string)) "more after" (Some "claude-x") next
  | Error e -> Alcotest.fail e);
  (match page {|{"data": [], "has_more": false, "last_id": null}|} with
  | Ok ([], None) -> ()
  | _ -> Alcotest.fail "the last page");
  match page {|{"error": {"type": "authentication_error"}}|} with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "an error taken for a list"

(* f2n0myx4: the catalog Vibe runs its models from. *)
let catalog () =
  let catalog s = Models.catalog_of_json (Yojson.Safe.from_string s) in
  let tools = {|"capabilities": {"completion_chat": true, "function_calling": true}|} in
  (match
     catalog
       (Printf.sprintf
          {|{"models": [
              {"id": "mistral-large-4-0", "label": "Mistral Large 4", "aliases": ["mistral-large-4"], "recommended": true, %s},
              {"id": "zai-glm-5-3", "label": "GLM 5.3", "provider": "mistral", "requires": null, %s},
              {"id": "no-label", %s},
              {"id": "no-tools", "label": "x", "capabilities": {"completion_chat": true, "function_calling": false}},
              {"id": "no-capabilities", "label": "x"},
              {"id": "other-provider", "label": "x", "provider": "zai", %s},
              {"id": "a-plan", "label": "x", "requires": {"plan": "pro"}, %s},
              {"id": "unknown-requires", "label": "x", "requires": "something", %s},
              {"id": "bad\u0001id", "label": "x", %s},
              {"id": 3, "label": "x", %s}]}|}
          tools tools tools tools tools tools tools tools)
   with
  | Ok models ->
      Alcotest.(check (list string)) "what Vibe runs, nothing behind a plan" [ "mistral-large-4-0"; "zai-glm-5-3"; "no-label" ] (ids models);
      Alcotest.(check (list string)) "named by their label, else their id" [ "Mistral Large 4"; "GLM 5.3"; "no-label" ]
        (List.map (fun (m : Models.model) -> m.name) models)
  | Error e -> Alcotest.fail e);
  (* Vibe's offer: "default" and its built-in ones (its aliases), then the
     catalog's others; when all of the catalog is left out, the first two
     remain. *)
  let vibe = List.find (fun (a : Agent.t) -> a.name = "vibe") Agent.all in
  (match catalog (Printf.sprintf {|{"models": [{"id": "mistral-large-4-0", %s}, {"id": "zai-glm-5-3", %s}]}|} tools tools) with
  | Ok l ->
      Alcotest.(check (list string)) "Vibe's offer" [ "default"; "mistral-large-4-0"; "mistral-medium-3.5"; "zai-glm-5-3" ]
        (ids (Models.merge ~aliases:vibe.aliases l))
  | Error e -> Alcotest.fail e);
  (match catalog (Printf.sprintf {|{"models": [{"id": "a-plan", "requires": {"plan": "pro"}, %s}]}|} tools) with
  | Ok l ->
      Alcotest.(check (list string)) "all left out: the built-in ones" [ "default"; "mistral-large-4-0"; "mistral-medium-3.5" ]
        (ids (Models.merge ~aliases:vibe.aliases l))
  | Error e -> Alcotest.fail e);
  match catalog {|{"data": [{"id": "mistral-large-4-0"}]}|} with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "a /v1/models list taken for a catalog"

let merge () =
  let api = [ { Models.id = "opus"; name = "dup"; other_names = [] }; { id = "claude-opus-5-5"; name = "Claude Opus 5.5"; other_names = [] } ] in
  Alcotest.(check (list string)) "aliases first, then the API's, without duplicates"
    [ "default"; "opus"; "claude-opus-5-5" ]
    (ids (Models.merge ~aliases:[ ("default", "Default"); ("opus", "Opus") ] api))

(* f2n0myx4: the names Vibe runs a model under, as it resolves them. *)
let listed () =
  let tools = {|"capabilities": {"function_calling": true}|} in
  let l =
    match
      Models.catalog_of_json
        (Yojson.Safe.from_string
           (Printf.sprintf
              {|{"models": [
                  {"id": "devstral-2-1", "label": "Devstral 2.1", "aliases": ["devstral-latest", "shared", "devstral-2-1", 3], %s},
                  {"id": "codestral-3", "label": "Codestral 3", "aliases": ["shared", "mistral-medium-3.5"], %s}]}|}
              tools tools))
    with
    | Ok l -> l
    | Error e -> Alcotest.fail e
  in
  Alcotest.(check (list (list string))) "other names: printable, not the id" [ [ "devstral-latest"; "shared" ]; [ "shared"; "mistral-medium-3.5" ] ]
    (List.map (fun (m : Models.model) -> m.other_names) l);
  let vibe = List.find (fun (a : Agent.t) -> a.name = "vibe") Agent.all in
  let listed name = Models.listed ~aliases:vibe.aliases l name in
  Alcotest.(check bool) "an id of the list" true (listed "codestral-3");
  Alcotest.(check bool) "an alias's id" true (listed "mistral-large-4-0");
  Alcotest.(check bool) "default, an alias" true (listed "default");
  Alcotest.(check bool) "another name of one model" true (listed "devstral-latest");
  Alcotest.(check bool) "another name that is an id" true (listed "mistral-medium-3.5");
  Alcotest.(check bool) "another name of two models: none" false (listed "shared");
  Alcotest.(check bool) "a label is no name" false (listed "Devstral 2.1");
  Alcotest.(check bool) "unknown" false (listed "mistral-small-2")

let () =
  Alcotest.run "models"
    [
      ( "models",
        [
          Alcotest.test_case "pages" `Quick pages;
          Alcotest.test_case "Vibe's catalog" `Quick catalog;
          Alcotest.test_case "merge" `Quick merge;
          Alcotest.test_case "listed" `Quick listed;
        ] );
    ]
