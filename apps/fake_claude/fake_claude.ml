(** A fake [claude] for adapter tests.

    It reads newline-delimited user messages on stdin and, for each one,
    emits a stream-json sequence chosen by the message's text. It never
    calls a model.

    - Text containing [crash]: init and some assistant text, then exit with
      status 1 without a result.
    - Text containing [hang]: start a background [sleep 0.5] that inherits
      stdout, then never answer. Killing this process therefore does not end
      its stdout at once, as when a real Claude has running tool processes.
    - Text containing [slow]: wait 1 second, then answer normally.
    - Anything else: init, assistant text, a tool call, its result, a final
      assistant message, and a result.

    If [FAKE_CLAUDE_PID_FILE] is set, the process writes its PID there on
    startup. *)

let emit line =
  print_endline line;
  flush stdout

let init = {|{"type":"system","subtype":"init","session_id":"fake-session"}|}

let events =
  [
    init;
    {|{"type":"assistant","session_id":"fake-session","message":{"role":"assistant","content":[{"type":"text","text":"fake reply"},{"type":"tool_use","id":"tool-1","name":"Bash","input":{"command":"echo hi"}}]}}|};
    {|{"type":"user","session_id":"fake-session","message":{"role":"user","content":[{"type":"tool_result","tool_use_id":"tool-1","content":"hi","is_error":false}]}}|};
    {|{"type":"assistant","session_id":"fake-session","message":{"role":"assistant","content":[{"type":"text","text":"fake done"}]}}|};
    {|{"type":"result","subtype":"success","is_error":false,"result":"fake done","session_id":"fake-session","total_cost_usd":0.0,"usage":{"input_tokens":10,"output_tokens":5}}|};
  ]

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec loop i =
    i + ln <= lh && (String.sub haystack i ln = needle || loop (i + 1))
  in
  loop 0

let () =
  (match Sys.getenv_opt "FAKE_CLAUDE_PID_FILE" with
  | Some file ->
      Out_channel.with_open_text file (fun oc ->
          output_string oc (string_of_int (Unix.getpid ())))
  | None -> ());
  let rec loop () =
    match input_line stdin with
    | line ->
        if contains line "crash" then (
          emit init;
          emit
            {|{"type":"assistant","session_id":"fake-session","message":{"role":"assistant","content":[{"type":"text","text":"about to crash"}]}}|};
          exit 1)
        else if contains line "hang" then ignore (Sys.command "sleep 0.5 &")
        else (
          if contains line "slow" then Unix.sleepf 1.0;
          List.iter emit events);
        loop ()
    | exception End_of_file -> ()
  in
  try loop () with Sys_error _ -> ()
