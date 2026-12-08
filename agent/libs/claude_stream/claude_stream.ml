(** Parser and mapper for the Claude Code [--output-format stream-json] stream.

    The stream-json shape is not a public, versioned contract. It is isolated
    here so the adapter can be pinned to a known CLI version. *)

type content =
  | Text of string
  | Thinking of string
  | Tool_use of { id : string; name : string; input : Yojson.Safe.t }
  | Tool_result of { tool_use_id : string; content : string; is_error : bool }
  | Other of Yojson.Safe.t

type event =
  | System_init of { session_id : string option; raw : Yojson.Safe.t }
  | Assistant of {
      session_id : string option;
      content : content list;
      raw : Yojson.Safe.t;
    }
  | User of {
      session_id : string option;
      content : content list;
      raw : Yojson.Safe.t;
    }
  | Result of {
      session_id : string option;
      subtype : string;
      is_error : bool;
      result : string option;
      total_cost_usd : float option;
      usage : Yojson.Safe.t option;
      raw : Yojson.Safe.t;
    }
  | Rate_limit of Yojson.Safe.t
  | Permission_request of {
      request_id : string;
      tool_name : string;
      input : Yojson.Safe.t;
      tool_use_id : string option;
      suggestions : Yojson.Safe.t list;
          (* [permission_suggestions]: permission updates (rules to add,
             mostly) that would stop Claude asking again, to send back with
             an "always allow" answer. *)
      suppress_always : bool;
          (* [suppress_always_allow_rule]: no "always allow" may be offered
             for this prompt. *)
    }
      (* A [control_request] with subtype [can_use_tool]: Claude asks the
         host whether a tool may run, and waits for a [control_response]
         (see [permission_response]). *)
  | Control_cancel of { request_id : string }
      (* Claude no longer waits for the answer to [request_id]. *)
  | Unknown of Yojson.Safe.t

let member = Acp.member
let string_member = Acp.string_member

let content_to_string (json : Yojson.Safe.t) =
  match json with
  | `String s -> s
  | `List xs ->
      xs
      |> List.map (fun item ->
             match string_member "text" item with
             | Some text -> text
             | None -> Yojson.Safe.to_string item)
      |> String.concat "\n"
  | other -> Yojson.Safe.to_string other

let content_of_json (json : Yojson.Safe.t) =
  match string_member "type" json with
  | Some "text" -> (
      match string_member "text" json with
      | Some text -> Text text
      | None -> Other json)
  | Some "thinking" -> (
      match (string_member "thinking" json, string_member "text" json) with
      | Some text, _ | None, Some text -> Thinking text
      | None, None -> Other json)
  | Some "tool_use" -> (
      match (string_member "id" json, string_member "name" json) with
      | Some id, Some name ->
          let input = Option.value (member "input" json) ~default:(`Assoc []) in
          Tool_use { id; name; input }
      | _ -> Other json)
  | Some "tool_result" -> (
      match string_member "tool_use_id" json with
      | Some tool_use_id ->
          let content =
            Option.value (member "content" json) ~default:(`String "")
            |> content_to_string
          in
          let is_error =
            match member "is_error" json with Some (`Bool b) -> b | _ -> false
          in
          Tool_result { tool_use_id; content; is_error }
      | None -> Other json)
  | _ -> Other json

let content_list = function
  | Some (`List xs) -> List.map content_of_json xs
  | _ -> []

let of_json (json : Yojson.Safe.t) =
  let session_id = string_member "session_id" json in
  match string_member "type" json with
  | Some "system" -> (
      match string_member "subtype" json with
      | Some "init" -> System_init { session_id; raw = json }
      | _ -> Unknown json)
  | Some "assistant" -> (
      match member "message" json with
      | Some message ->
          Assistant
            { session_id; content = content_list (member "content" message); raw = json }
      | None -> Unknown json)
  | Some "user" -> (
      match member "message" json with
      | Some message ->
          User
            { session_id; content = content_list (member "content" message); raw = json }
      | None -> Unknown json)
  | Some "result" ->
      let subtype =
        Option.value (string_member "subtype" json) ~default:"unknown"
      in
      let is_error = match member "is_error" json with Some (`Bool b) -> b | _ -> false in
      let result =
        match member "result" json with Some (`String s) -> Some s | _ -> None
      in
      let total_cost_usd =
        match member "total_cost_usd" json with
        | Some (`Float f) -> Some f
        | Some (`Int n) -> Some (float_of_int n)
        | _ -> None
      in
      Result
        {
          session_id;
          subtype;
          is_error;
          result;
          total_cost_usd;
          usage = member "usage" json;
          raw = json;
        }
  | Some "rate_limit_event" -> Rate_limit json
  | Some "control_request" -> (
      match (string_member "request_id" json, member "request" json) with
      | Some request_id, Some request
        when string_member "subtype" request = Some "can_use_tool" -> (
          match string_member "tool_name" request with
          | Some tool_name ->
              Permission_request
                {
                  request_id;
                  tool_name;
                  input = Option.value (member "input" request) ~default:(`Assoc []);
                  tool_use_id = string_member "tool_use_id" request;
                  suggestions =
                    (match member "permission_suggestions" request with
                    | Some (`List updates) -> updates
                    | _ -> []);
                  suppress_always =
                    member "suppress_always_allow_rule" request = Some (`Bool true);
                }
          | None -> Unknown json)
      | _ -> Unknown json)
  | Some "control_cancel_request" -> (
      match string_member "request_id" json with
      | Some request_id -> Control_cancel { request_id }
      | None -> Unknown json)
  | _ -> Unknown json

let user_message text =
  `Assoc
    [
      ("type", `String "user");
      ("session_id", `String "");
      ( "message",
        `Assoc
          [
            ("role", `String "user");
            ( "content",
              `List
                [ `Assoc [ ("type", `String "text"); ("text", `String text) ] ]
            );
          ] );
      ("parent_tool_use_id", `Null);
    ]

(* The host's answer to a [Permission_request]: run the tool with [input]
   (possibly changed), optionally applying permission [updates] so that
   Claude does not ask again, or refuse with a message Claude gets to see. *)
let permission_response ~request_id decision =
  let response =
    match decision with
    | `Allow input -> [ ("behavior", `String "allow"); ("updatedInput", input) ]
    | `Allow_always (input, updates) ->
        [
          ("behavior", `String "allow");
          ("updatedInput", input);
          ("updatedPermissions", `List updates);
        ]
    | `Deny message -> [ ("behavior", `String "deny"); ("message", `String message) ]
  in
  `Assoc
    [
      ("type", `String "control_response");
      ( "response",
        `Assoc
          [
            ("subtype", `String "success");
            ("request_id", `String request_id);
            ("response", `Assoc response);
          ] );
    ]

(* Asks Claude to stop the running turn, as the Agent SDK's [interrupt]
   does. Claude answers with a [control_response] carrying [request_id],
   then ends the turn with a [result]. *)
let interrupt_request ~request_id =
  `Assoc
    [
      ("type", `String "control_request");
      ("request_id", `String request_id);
      ("request", `Assoc [ ("subtype", `String "interrupt") ]);
    ]

let tool_kind = function
  | "Read" -> "read"
  | "Edit" | "Write" | "NotebookEdit" -> "edit"
  | "Bash" | "BashOutput" | "KillShell" -> "execute"
  | "Grep" | "Glob" -> "search"
  | "WebFetch" -> "fetch"
  | "Task" -> "think"
  | _ -> "other"

(* Cut at the start of a character: back over UTF-8's continuation bytes,
   so that what was valid UTF-8 stays so. *)
let truncate ?(max = 120) text =
  if String.length text <= max then text
  else
    let rec start i = if i > 0 && Char.code text.[i] land 0xC0 = 0x80 then start (i - 1) else i in
    String.sub text 0 (start (max - 1)) ^ "…"

let tool_title name (input : Yojson.Safe.t) =
  let field key =
    match string_member key input with Some s -> Some s | None -> None
  in
  let title =
    match name with
    | "Bash" -> Option.value (field "command") ~default:"Run command"
    | "Read" | "Edit" | "Write" | "NotebookEdit" ->
        Option.value (field "file_path") ~default:name
    | _ -> name
  in
  truncate title

let usage_used (usage : Yojson.Safe.t) =
  let get key =
    match Acp.int_member key usage with Some n -> n | None -> 0
  in
  get "input_tokens"
  + get "output_tokens"
  + get "cache_read_input_tokens"
  + get "cache_creation_input_tokens"

let stop_reason_of_result ~subtype ~is_error =
  if is_error then Acp.Refusal
  else
    match subtype with
    | "error_max_turns" -> Acp.Max_turn_requests
    | _ -> Acp.End_turn
