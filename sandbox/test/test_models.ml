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

let merge () =
  let api = [ { Models.id = "opus"; name = "dup" }; { id = "claude-opus-5-5"; name = "Claude Opus 5.5" } ] in
  Alcotest.(check (list string)) "aliases first, then the API's, without duplicates"
    [ "default"; "opus"; "claude-opus-5-5" ]
    (ids (Models.merge ~aliases:[ ("default", "Default"); ("opus", "Opus") ] api))

let () =
  Alcotest.run "models"
    [ ("models", [ Alcotest.test_case "pages" `Quick pages; Alcotest.test_case "merge" `Quick merge ]) ]
