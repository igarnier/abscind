(** A fake [claude] for adapter tests.

    It reads newline-delimited user messages on stdin and emits a canned
    stream-json sequence for each one: init, assistant text, a tool call, its
    result, a final assistant message, and a result. It never calls a model. *)

let emit line =
  print_endline line;
  flush stdout

let events =
  [
    {|{"type":"system","subtype":"init","session_id":"fake-session"}|};
    {|{"type":"assistant","session_id":"fake-session","message":{"role":"assistant","content":[{"type":"text","text":"fake reply"},{"type":"tool_use","id":"tool-1","name":"Bash","input":{"command":"echo hi"}}]}}|};
    {|{"type":"user","session_id":"fake-session","message":{"role":"user","content":[{"type":"tool_result","tool_use_id":"tool-1","content":"hi","is_error":false}]}}|};
    {|{"type":"assistant","session_id":"fake-session","message":{"role":"assistant","content":[{"type":"text","text":"fake done"}]}}|};
    {|{"type":"result","subtype":"success","is_error":false,"result":"fake done","session_id":"fake-session","total_cost_usd":0.0,"usage":{"input_tokens":10,"output_tokens":5}}|};
  ]

let () =
  let rec loop () =
    match input_line stdin with
    | _line ->
        List.iter emit events;
        loop ()
    | exception End_of_file -> ()
  in
  try loop () with Sys_error _ -> ()
