(** A fake [claude] for adapter tests.

    It reads newline-delimited stream-json messages on stdin and never calls a
    model. A user message starts a turn whose behaviour is chosen by its text:

    - containing [crash]: init and some assistant text, then exit with status
      1 without a result.
    - containing [hang]: never finish by itself, but honour an interrupt
      (answer it, then end the turn with an error result, as Claude does).
    - containing [stubborn]: never finish, and ignore interrupts. A
      background [sleep 1] inherits stdout, so killing this process does not
      end its stdout at once, as when a real Claude has running tool
      processes.
    - containing [slow]: wait 1 second, then answer normally.
    - anything else: init, assistant text, a tool call, its result, a final
      assistant message, and a result.

    A [control_request] with subtype [interrupt] is answered with a
    [control_response], whatever the state.

    If [FAKE_CLAUDE_PID_FILE] is set, the process writes its PID there on
    startup. *)

let emit line =
  print_endline line;
  flush stdout

let emit_json json = emit (Yojson.Safe.to_string json)

let init = {|{"type":"system","subtype":"init","session_id":"fake-session"}|}

let events =
  [
    init;
    {|{"type":"assistant","session_id":"fake-session","message":{"role":"assistant","content":[{"type":"text","text":"fake reply"},{"type":"tool_use","id":"tool-1","name":"Bash","input":{"command":"echo hi"}}]}}|};
    {|{"type":"user","session_id":"fake-session","message":{"role":"user","content":[{"type":"tool_result","tool_use_id":"tool-1","content":"hi","is_error":false}]}}|};
    {|{"type":"assistant","session_id":"fake-session","message":{"role":"assistant","content":[{"type":"text","text":"fake done"}]}}|};
    {|{"type":"result","subtype":"success","is_error":false,"result":"fake done","session_id":"fake-session","total_cost_usd":0.0,"usage":{"input_tokens":10,"output_tokens":5}}|};
  ]

let interrupted_result =
  {|{"type":"result","subtype":"error_during_execution","is_error":true,"session_id":"fake-session","usage":{"input_tokens":1,"output_tokens":0}}|}

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec loop i =
    i + ln <= lh && (String.sub haystack i ln = needle || loop (i + 1))
  in
  loop 0

type turn = Idle | Hanging | Stubborn

let member key = function
  | `Assoc fields -> List.assoc_opt key fields
  | _ -> None

let () =
  (match Sys.getenv_opt "FAKE_CLAUDE_PID_FILE" with
  | Some file ->
      Out_channel.with_open_text file (fun oc ->
          output_string oc (string_of_int (Unix.getpid ())))
  | None -> ());
  let turn = ref Idle in
  let control json =
    let request_id = Option.value (member "request_id" json) ~default:`Null in
    let subtype = Option.bind (member "request" json) (member "subtype") in
    if subtype = Some (`String "interrupt") then (
      emit_json
        (`Assoc
          [
            ("type", `String "control_response");
            ( "response",
              `Assoc
                [ ("subtype", `String "success"); ("request_id", request_id) ]
            );
          ]);
      if !turn = Hanging then (
        emit interrupted_result;
        turn := Idle))
  in
  let user line =
    if contains line "crash" then (
      emit init;
      emit
        {|{"type":"assistant","session_id":"fake-session","message":{"role":"assistant","content":[{"type":"text","text":"about to crash"}]}}|};
      exit 1)
    else if contains line "stubborn" then (
      turn := Stubborn;
      ignore (Sys.command "sleep 1 &"))
    else if contains line "hang" then (
      emit init;
      turn := Hanging)
    else (
      if contains line "slow" then Unix.sleepf 1.0;
      List.iter emit events)
  in
  let rec loop () =
    match input_line stdin with
    | line ->
        (match Yojson.Safe.from_string line with
        | json when member "type" json = Some (`String "control_request") ->
            control json
        | _ -> user line
        | exception Yojson.Json_error _ -> ());
        loop ()
    | exception End_of_file -> ()
  in
  try loop () with Sys_error _ -> ()
