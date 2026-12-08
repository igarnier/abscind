(** A fake [claude] for adapter tests.

    It reads newline-delimited stream-json messages on stdin and never calls a
    model. A user message starts a turn whose behaviour is chosen by its text:

    - containing [crash]: init and some assistant text, then exit with status
      1 without a result.
    - containing [killed]: init, then SIGKILL, from itself.
    - containing [mute]: init, then close stdout, and go on without it.
    - containing [hang]: never finish by itself, but honour an interrupt
      (answer it, then end the turn with an error result, as Claude does).
    - containing [stubborn]: never finish, and ignore interrupts. A
      background [sleep 1] inherits stdout, so killing this process does not
      end its stdout at once, as when a real Claude has running tool
      processes.
    - containing [slow]: wait 1 second, then answer normally.
    - containing [permission]: announce a Bash tool call, then ask the host
      for permission to run it ([can_use_tool]). The turn ends once the host
      answers: the tool result is ["ran: <command>"] (from the answer's
      [updatedInput]) if allowed, followed by
      [" remembered: <updatedPermissions>"] if the answer has some, and the
      denial message as an error if not. The request suggests one rule to
      remember, unless the text also contains [suppress], in which case it
      forbids offering "always allow".
    - anything else: init, assistant text, a tool call, its result, a final
      assistant message, and a result.

    A [control_request] with subtype [interrupt] is answered with a
    [control_response], whatever the state.

    If [FAKE_CLAUDE_PID_FILE] is set, the process writes its PID there on
    startup. If [FAKE_CLAUDE_STARTS] is set, it adds a line to that file. If [FAKE_CLAUDE_EXIT_DELAY] is set (seconds), it waits that
    long after its stdin ends before exiting, as a real Claude saving its
    session does. *)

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

type turn = Idle | Hanging | Stubborn | Awaiting_permission

let member = Json_member.member

(* For tests: with FAKE_CLAUDE_RECORD set, record the arguments, and the
   --mcp-config file's content and permissions, in that file. *)
let () =
  match Sys.getenv_opt "FAKE_CLAUDE_RECORD" with
  | None | Some "" -> ()
  | Some record ->
      let args = Array.to_list Sys.argv in
      let rec config = function
        | "--mcp-config" :: path :: _ -> Some path
        | _ :: rest -> config rest
        | [] -> None
      in
      let content, perm =
        match config args with
        | Some path ->
            ( In_channel.with_open_bin path In_channel.input_all,
              Printf.sprintf "%o" (Unix.stat path).Unix.st_perm )
        | None -> ("", "")
      in
      Out_channel.with_open_bin record (fun oc ->
          Printf.fprintf oc "%s\n%s\n%s\n" (String.concat " " (List.tl args)) perm content)

let () =
  (match Sys.getenv_opt "FAKE_CLAUDE_PID_FILE" with
  | Some file ->
      Out_channel.with_open_text file (fun oc ->
          output_string oc (string_of_int (Unix.getpid ())))
  | None -> ());
  (match Sys.getenv_opt "FAKE_CLAUDE_STARTS" with
  | None | Some "" -> ()
  | Some file ->
      Out_channel.with_open_gen [ Open_append; Open_creat ] 0o600 file (fun oc -> output_string oc "started\n"));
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
  let answer json =
    let response = Option.bind (member "response" json) (member "response") in
    let behavior = Option.bind response (member "behavior") in
    let tool_result content is_error =
      emit_json
        (`Assoc
          [
            ("type", `String "user");
            ("session_id", `String "fake-session");
            ( "message",
              `Assoc
                [
                  ("role", `String "user");
                  ( "content",
                    `List
                      [
                        `Assoc
                          [
                            ("type", `String "tool_result");
                            ("tool_use_id", `String "tool-1");
                            ("content", `String content);
                            ("is_error", `Bool is_error);
                          ];
                      ] );
                ] );
          ])
    in
    if !turn = Awaiting_permission then (
      (match behavior with
      | Some (`String "allow") ->
          let command =
            match
              Option.bind (Option.bind response (member "updatedInput")) (member "command")
            with
            | Some (`String command) -> command
            | _ -> "?"
          in
          let remembered =
            match Option.bind response (member "updatedPermissions") with
            | Some updates -> " remembered: " ^ Yojson.Safe.to_string updates
            | None -> ""
          in
          tool_result ("ran: " ^ command ^ remembered) false
      | _ ->
          let message =
            match Option.bind response (member "message") with
            | Some (`String message) -> message
            | _ -> "denied"
          in
          tool_result message true);
      emit (List.nth events 4);
      turn := Idle)
  in
  let user line =
    if contains line "crash" then (
      emit init;
      emit
        {|{"type":"assistant","session_id":"fake-session","message":{"role":"assistant","content":[{"type":"text","text":"about to crash"}]}}|};
      exit 1)
    else if contains line "killed" then (
      emit init;
      Unix.kill (Unix.getpid ()) Sys.sigkill)
    else if contains line "mute" then (
      emit init;
      Unix.close Unix.stdout;
      Unix.sleep 60)
    else if contains line "stubborn" then (
      turn := Stubborn;
      ignore (Sys.command "sleep 1 &"))
    else if contains line "permission" then (
      emit init;
      emit
        {|{"type":"assistant","session_id":"fake-session","message":{"role":"assistant","content":[{"type":"tool_use","id":"tool-1","name":"Bash","input":{"command":"echo hi"}}]}}|};
      emit
        (if contains line "suppress" then
           {|{"type":"control_request","request_id":"perm-1","request":{"subtype":"can_use_tool","tool_name":"Bash","display_name":"Bash","input":{"command":"echo hi"},"tool_use_id":"tool-1","description":"Print hi","permission_suggestions":[{"type":"addRules","rules":[{"toolName":"Bash"}],"behavior":"allow","destination":"localSettings"}],"suppress_always_allow_rule":true}}|}
         else
           {|{"type":"control_request","request_id":"perm-1","request":{"subtype":"can_use_tool","tool_name":"Bash","display_name":"Bash","input":{"command":"echo hi"},"tool_use_id":"tool-1","description":"Print hi","permission_suggestions":[{"type":"addRules","rules":[{"toolName":"Bash","ruleContent":"echo hi"}],"behavior":"allow","destination":"localSettings"}]}}|});
      turn := Awaiting_permission)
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
        | json when member "type" json = Some (`String "control_response") ->
            answer json
        | _ -> user line
        | exception Yojson.Json_error _ -> ());
        loop ()
    | exception End_of_file -> (
        match Option.bind (Sys.getenv_opt "FAKE_CLAUDE_EXIT_DELAY") float_of_string_opt with
        | Some delay -> Unix.sleepf delay
        | None -> ())
  in
  try loop () with Sys_error _ -> ()
