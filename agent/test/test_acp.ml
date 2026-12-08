open Acp

let test_text_block () =
  let json = content_block_to_json (Text "hello") in
  match content_block_of_json json with
  | Ok (Text "hello") -> ()
  | Ok _ -> Alcotest.fail "wrong text block"
  | Error message -> Alcotest.fail message

let test_resource_link () =
  let block =
    Resource_link
      { uri = "file:///tmp/x"; name = "x"; mime_type = Some "text/plain" }
  in
  match content_block_of_json (content_block_to_json block) with
  | Ok decoded when decoded = block -> ()
  | Ok _ -> Alcotest.fail "wrong resource link"
  | Error message -> Alcotest.fail message

let test_prompt () =
  let prompt = [ Text "one"; Text "two" ] in
  match prompt_of_json (prompt_to_json prompt) with
  | Ok decoded when decoded = prompt -> ()
  | Ok _ -> Alcotest.fail "wrong prompt"
  | Error message -> Alcotest.fail message

let test_stop_reasons () =
  List.iter
    (fun reason ->
      let json = string_of_stop_reason reason in
      Alcotest.(check bool) json true (stop_reason_of_string json = reason))
    [ End_turn; Max_tokens; Max_turn_requests; Refusal; Cancelled ]

let test_session_update () =
  let params =
    session_update_params ~session_id:"s-1"
      ~update:(agent_message_chunk ~text:"hi")
  in
  match session_update_of_params params with
  | Ok update ->
      Alcotest.(check string) "session id" "s-1" update.session_id;
      Alcotest.(check string) "kind" "agent_message_chunk" update.kind
  | Error message -> Alcotest.fail message

let test_permission () =
  let params =
    obj
      [
        ("sessionId", str "s-1");
        ("toolCall", obj [ ("toolCallId", str "t-1") ]);
        ( "options",
          list permission_option_to_json
            [
              { option_id = "allow"; name = "Allow"; kind = "allow_once" };
              { option_id = "deny"; name = "Deny"; kind = "reject_once" };
            ] );
      ]
  in
  match permission_request_of_params params with
  | Error message -> Alcotest.fail message
  | Ok request ->
      Alcotest.(check int) "options" 2 (List.length request.options);
      let response = permission_response_selected "allow" in
      Alcotest.(check (option string)) "selected" (Some "allow")
        (permission_outcome_of_response response);
      Alcotest.(check (option string)) "cancelled" None
        (permission_outcome_of_response permission_response_cancelled)

let test_uuid () =
  let id = uuid () in
  Alcotest.(check int) "length" 36 (String.length id);
  Alcotest.(check char) "hyphen 8" '-' id.[8];
  Alcotest.(check char) "hyphen 13" '-' id.[13];
  Alcotest.(check char) "hyphen 18" '-' id.[18];
  Alcotest.(check char) "hyphen 23" '-' id.[23]

let test_exit_status () =
  let check name expected status =
    Alcotest.(check string) name expected
      (Yojson.Safe.to_string (terminal_exit_status status))
  in
  check "exited" {|{"exitCode":3}|} (Exited 3);
  check "killed" {|{"signal":"SIGKILL"}|} (Signaled Sys.sigkill);
  check "terminated" {|{"signal":"SIGTERM"}|} (Signaled Sys.sigterm);
  check "unknown signal" {|{"signal":"40"}|} (Signaled 40);
  check "unknown signal, negative" {|{"signal":"-1000"}|} (Signaled (-1000));
  Alcotest.(check (list int)) "signals' numbers" [ 9; 15; 2; 40 ]
    (List.map signal_number [ Sys.sigkill; Sys.sigterm; Sys.sigint; 40 ]);
  Alcotest.(check string) "output while running"
    {|{"output":"x","truncated":false}|}
    (Yojson.Safe.to_string
       (terminal_output_result ~output:"x" ~truncated:false ~exit_status:None));
  Alcotest.(check string) "output after exit"
    {|{"output":"x","truncated":true,"exitStatus":{"exitCode":0}}|}
    (Yojson.Safe.to_string
       (terminal_output_result ~output:"x" ~truncated:true
          ~exit_status:(Some (Exited 0))))

let () =
  Alcotest.run "acp"
    [
      ( "codec",
        [
          Alcotest.test_case "text block" `Quick test_text_block;
          Alcotest.test_case "resource link" `Quick test_resource_link;
          Alcotest.test_case "prompt" `Quick test_prompt;
          Alcotest.test_case "stop reasons" `Quick test_stop_reasons;
          Alcotest.test_case "session update" `Quick test_session_update;
          Alcotest.test_case "permission" `Quick test_permission;
          Alcotest.test_case "uuid" `Quick test_uuid;
          Alcotest.test_case "exit status" `Quick test_exit_status;
        ] );
    ]
