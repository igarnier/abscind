(** The subset of ACP v1 we actually use.

    ACP is deliberately left as JSON for session updates and tool calls: the
    protocol is extensible, and preserving unknown fields is more useful than a
    closed OCaml variant that has to chase every schema addition. The pieces
    that agentd and the adapter must interpret are typed below. *)

type json = Yojson.Safe.t

let protocol_version = 1

(* ------------------------------------------------------------------ *)
(* Error codes                                                          *)
(* ------------------------------------------------------------------ *)

module Error = struct
  type code = Auth_required | Resource_not_found | Request_cancelled

  (* The only place where ACP's codes appear as integers. *)
  let int_of_code = function
    | Auth_required -> -32000
    | Resource_not_found -> -32002
    | Request_cancelled -> -32800

  let code_of (error : Jsonrpc.Error.t) =
    match error.code with
    | Other -32000 -> Some Auth_required
    | Other -32002 -> Some Resource_not_found
    | Other -32800 -> Some Request_cancelled
    | _ -> None

  let make ?data code message =
    Jsonrpc.Error.make ?data (Other (int_of_code code)) message

  let auth_required ?data message = make ?data Auth_required message
  let resource_not_found ?data message = make ?data Resource_not_found message
  let request_cancelled ?data message = make ?data Request_cancelled message

  let session_not_found ~session_id =
    resource_not_found
      ~data:(`Assoc [ ("sessionId", `String session_id) ])
      ("unknown session: " ^ session_id)

  let terminal_not_found ~terminal_id =
    resource_not_found
      ~data:(`Assoc [ ("terminalId", `String terminal_id) ])
      ("unknown terminal: " ^ terminal_id)
end

(* ------------------------------------------------------------------ *)
(* Small JSON helpers                                                   *)
(* ------------------------------------------------------------------ *)

let obj fields : Yojson.Safe.t = `Assoc fields
let str s = `String s
let int n = `Int n
let bool b = `Bool b
let list f xs = `List (List.map f xs)

let member key = function
  | `Assoc fields -> List.assoc_opt key fields
  | _ -> None

let string_member key (json : Yojson.Safe.t) =
  match member key json with Some (`String s) -> Some s | _ -> None

let int_member key json =
  match member key json with
  | Some (`Int n) -> Some n
  | Some (`Intlit s) -> int_of_string_opt s
  | _ -> None

let bool_member key json =
  match member key json with Some (`Bool b) -> Some b | _ -> None

let list_member key (json : Yojson.Safe.t) =
  match member key json with Some (`List xs) -> Some xs | _ -> None

let assoc_member key json =
  match member key json with Some (`Assoc _ as a) -> Some a | _ -> None

(* ------------------------------------------------------------------ *)
(* Content blocks                                                       *)
(* ------------------------------------------------------------------ *)

type resource_link = { uri : string; name : string; mime_type : string option }

type content_block =
  | Text of string
  | Resource_link of resource_link
  | Raw of Yojson.Safe.t

let content_block_of_json (json : Yojson.Safe.t) =
  match json with
  | `Assoc _ -> (
      match string_member "type" json with
      | Some "text" -> (
          match string_member "text" json with
          | Some text -> Ok (Text text)
          | None -> Error "text content block is missing text")
      | Some "resource_link" -> (
          match (string_member "uri" json, string_member "name" json) with
          | Some uri, Some name ->
              Ok (Resource_link { uri; name; mime_type = string_member "mimeType" json })
          | _ -> Error "resource_link content block is missing uri or name")
      | Some _ -> Ok (Raw json)
      | None -> Error "content block is missing type")
  | _ -> Error "content block must be a JSON object"

let content_block_to_json = function
  | Text text -> obj [ ("type", str "text"); ("text", str text) ]
  | Resource_link { uri; name; mime_type } ->
      obj
        ([ ("type", str "resource_link"); ("uri", str uri); ("name", str name) ]
        @ match mime_type with Some m -> [ ("mimeType", str m) ] | None -> [])
  | Raw json -> json

let rec map_result f = function
  | [] -> Ok []
  | x :: xs -> (
      match f x with
      | Error e -> Error e
      | Ok y -> (
          match map_result f xs with Ok ys -> Ok (y :: ys) | Error e -> Error e))

let prompt_of_json (json : Yojson.Safe.t) =
  match json with
  | `List xs -> map_result content_block_of_json xs
  | _ -> Error "prompt must be an array of content blocks"

let prompt_to_json prompt = list content_block_to_json prompt

(* ------------------------------------------------------------------ *)
(* Stop reasons                                                         *)
(* ------------------------------------------------------------------ *)

type stop_reason =
  | End_turn
  | Max_tokens
  | Max_turn_requests
  | Refusal
  | Cancelled
  | Other_stop of string

let stop_reason_of_string = function
  | "end_turn" -> End_turn
  | "max_tokens" -> Max_tokens
  | "max_turn_requests" -> Max_turn_requests
  | "refusal" -> Refusal
  | "cancelled" -> Cancelled
  | other -> Other_stop other

let string_of_stop_reason = function
  | End_turn -> "end_turn"
  | Max_tokens -> "max_tokens"
  | Max_turn_requests -> "max_turn_requests"
  | Refusal -> "refusal"
  | Cancelled -> "cancelled"
  | Other_stop other -> other

(* ------------------------------------------------------------------ *)
(* Session updates                                                      *)
(* ------------------------------------------------------------------ *)

(* A session id from the other side, before anything uses it as a key or
   puts it in a path (S5): 1 to 128 characters, letters, digits and
   [-_.:], the first a letter or digit (never "." nor ".."). *)
let valid_session_id s =
  let n = String.length s in
  n >= 1 && n <= 128
  && (match s.[0] with 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' -> true | _ -> false)
  && String.for_all
       (function 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | ':' -> true | _ -> false)
       s

type session_update = {
  session_id : string;
  update : Yojson.Safe.t;
  kind : string;
}

let session_update_of_params (params : Yojson.Safe.t) =
  match string_member "sessionId" params with
  | None -> Error "session/update is missing sessionId"
  | Some session_id when not (valid_session_id session_id) -> Error "session/update: an invalid sessionId"
  | Some session_id -> (
      match member "update" params with
      | Some (`Assoc _ as update) -> (
          match string_member "sessionUpdate" update with
          | Some kind -> Ok { session_id; update; kind }
          | None -> Error "session update is missing sessionUpdate")
      | _ -> Error "session/update is missing update object")

let session_update_params ~session_id ~update =
  obj [ ("sessionId", str session_id); ("update", update) ]

let text_content text = content_block_to_json (Text text)

(* Session update constructors used by the mock and Claude adapters. *)

let user_message_chunk ~text =
  obj [ ("sessionUpdate", str "user_message_chunk"); ("content", text_content text) ]

let agent_message_chunk ~text =
  obj
    [
      ("sessionUpdate", str "agent_message_chunk");
      ("content", text_content text);
    ]

let agent_thought_chunk ~text =
  obj
    [
      ("sessionUpdate", str "agent_thought_chunk");
      ("content", text_content text);
    ]

let tool_call_content text =
  obj [ ("type", str "content"); ("content", text_content text) ]

let tool_call ~tool_call_id ~title ?name ~kind ~status ?raw_input ?content () =
  obj
    ([
       ("sessionUpdate", str "tool_call");
       ("toolCallId", str tool_call_id);
       ("title", str title);
       ("kind", str kind);
       ("status", str status);
     ]
    @ (match name with Some n -> [ ("name", str n) ] | None -> [])
    @ (match raw_input with Some j -> [ ("rawInput", j) ] | None -> [])
    @ (match content with Some c -> [ ("content", `List c) ] | None -> []))

let tool_call_update ~tool_call_id ?status ?content () =
  obj
    ([
       ("sessionUpdate", str "tool_call_update");
       ("toolCallId", str tool_call_id);
     ]
    @ (match status with Some s -> [ ("status", str s) ] | None -> [])
    @ (match content with Some c -> [ ("content", `List c) ] | None -> []))

let plan ~entries = obj [ ("sessionUpdate", str "plan"); ("entries", `List entries) ]

let usage_update ~used ~size ?cost () =
  obj
    ([
       ("sessionUpdate", str "usage_update");
       ("used", int used);
       ("size", int size);
     ]
    @
    match cost with
    | Some (amount, currency) ->
        [ ("cost", obj [ ("amount", `Float amount); ("currency", str currency) ]) ]
    | None -> [])

let notice ~severity ~title ?description () =
  obj
    ([
       ("sessionUpdate", str "notice");
       ("severity", str severity);
       ("title", str title);
     ]
    @ match description with Some d -> [ ("description", str d) ] | None -> [])

(* ------------------------------------------------------------------ *)
(* Permission requests                                                  *)
(* ------------------------------------------------------------------ *)

type permission_option = { option_id : string; name : string; kind : string }

type permission_request = {
  session_id : string;
  tool_call : Yojson.Safe.t;
  options : permission_option list;
}

let permission_option_of_json (json : Yojson.Safe.t) =
  match
    ( string_member "optionId" json,
      string_member "name" json,
      string_member "kind" json )
  with
  | Some option_id, Some name, Some kind -> Ok { option_id; name; kind }
  | _ -> Error "permission option is missing optionId, name, or kind"

let permission_request_of_params (params : Yojson.Safe.t) =
  match string_member "sessionId" params with
  | None -> Error "permission request is missing sessionId"
  | Some session_id when not (valid_session_id session_id) -> Error "permission request: an invalid sessionId"
  | Some session_id -> (
      match (member "toolCall" params, list_member "options" params) with
      | Some tool_call, Some option_jsons -> (
          match map_result permission_option_of_json option_jsons with
          | Error e -> Error e
          | Ok options -> Ok { session_id; tool_call; options })
      | _ -> Error "permission request is missing toolCall or options")

let permission_option_to_json o =
  obj [ ("optionId", str o.option_id); ("name", str o.name); ("kind", str o.kind) ]

let permission_response_selected option_id =
  obj
    [
      ( "outcome",
        obj [ ("outcome", str "selected"); ("optionId", str option_id) ] );
    ]

let permission_response_cancelled =
  obj [ ("outcome", obj [ ("outcome", str "cancelled") ]) ]

let permission_outcome_of_response (json : Yojson.Safe.t) =
  match member "outcome" json with
  | Some (`Assoc _ as outcome) -> (
      match string_member "outcome" outcome with
      | Some "selected" -> (
          match string_member "optionId" outcome with
          | Some id -> Some id
          | None -> None)
      | Some "cancelled" -> None
      | _ -> None)
  | _ -> None

(* ------------------------------------------------------------------ *)
(* Request parameters                                                   *)
(* ------------------------------------------------------------------ *)

let client_info ~name ~version = obj [ ("name", str name); ("version", str version) ]

let client_capabilities () =
  obj
    [
      ( "fs",
        obj [ ("readTextFile", bool true); ("writeTextFile", bool true) ] );
      ("terminal", bool true);
      ("auth", obj [ ("terminal", bool false) ]);
    ]

let initialize_params ~client_info ?capabilities () =
  obj
    [
      ("protocolVersion", int protocol_version);
      ( "clientCapabilities",
        Option.value capabilities ~default:(client_capabilities ()) );
      ("clientInfo", client_info);
    ]

let new_session_params ~cwd ?(additional_directories = [])
    ?(mcp_servers = []) ?system_prompt () =
  obj
    ([ ("cwd", str cwd) ]
    @ (match additional_directories with
      | [] -> []
      | ds -> [ ("additionalDirectories", list str ds) ])
    (* Always sent, even empty: ACP 0.11's schema marks [mcpServers] as
       required, and agents built on the official SDK (vibe-acp) refuse
       session/new without it. *)
    @ [ ("mcpServers", `List mcp_servers) ]
    @
    match system_prompt with
    | Some p -> [ ("systemPrompt", str p) ]
    | None -> [])

let prompt_params ~session_id ~prompt =
  obj [ ("sessionId", str session_id); ("prompt", prompt_to_json prompt) ]

let cancel_params ~session_id = obj [ ("sessionId", str session_id) ]
let close_params ~session_id = obj [ ("sessionId", str session_id) ]
let delete_params ~session_id = obj [ ("sessionId", str session_id) ]

let read_text_file_params ~session_id ~path ?line ?limit () =
  obj
    ([ ("sessionId", str session_id); ("path", str path) ]
    @ (match line with Some n -> [ ("line", int n) ] | None -> [])
    @ match limit with Some n -> [ ("limit", int n) ] | None -> [])

let write_text_file_params ~session_id ~path ~content =
  obj [ ("sessionId", str session_id); ("path", str path); ("content", str content) ]

let terminal_create_params ~session_id ~command ?(args = []) ?(env = []) ?cwd
    ?output_byte_limit () =
  obj
    ([
       ("sessionId", str session_id);
       ("command", str command);
       ("args", list str args);
       ( "env",
         list
           (fun (name, value) ->
             obj [ ("name", str name); ("value", str value) ])
           env );
     ]
    @ (match cwd with Some c -> [ ("cwd", str c) ] | None -> [])
    @
    match output_byte_limit with
    | Some n -> [ ("outputByteLimit", int n) ]
    | None -> [])

let terminal_id_params ~session_id ~terminal_id =
  obj [ ("sessionId", str session_id); ("terminalId", str terminal_id) ]

let agent_capabilities ?(load_session = false) ?(prompt_image = false)
    ?(prompt_audio = false) ?(embedded_context = false) ?(mcp_http = false)
    ?(mcp_sse = false) ?(session_close = true) ?(session_list = false)
    ?(session_resume = false) () =
  let session_capabilities =
    (if session_close then [ ("close", obj []) ] else [])
    @ (if session_list then [ ("list", obj []) ] else [])
    @ if session_resume then [ ("resume", obj []) ] else []
  in
  obj
    ([
       ("loadSession", bool load_session);
       ( "promptCapabilities",
         obj
           [
             ("image", bool prompt_image);
             ("audio", bool prompt_audio);
             ("embeddedContext", bool embedded_context);
           ] );
       ( "mcpCapabilities",
         obj [ ("http", bool mcp_http); ("sse", bool mcp_sse) ] );
     ]
    @
    match session_capabilities with
    | [] -> []
    | caps -> [ ("sessionCapabilities", obj caps) ])

let initialize_result ~agent_info ?capabilities () =
  obj
    [
      ("protocolVersion", int protocol_version);
      ("agentCapabilities", Option.value capabilities ~default:(agent_capabilities ()));
      ("authMethods", `List []);
      ("agentInfo", agent_info);
    ]

let new_session_result ~session_id =
  obj [ ("sessionId", str session_id) ]

type session_info = {
  session_id : string;
  cwd : string;
  title : string option;
  updated_at : string option;
}

let session_info_to_json info =
  obj
    ([ ("sessionId", str info.session_id); ("cwd", str info.cwd) ]
    @ (match info.title with Some t -> [ ("title", str t) ] | None -> [])
    @
    match info.updated_at with
    | Some t -> [ ("updatedAt", str t) ]
    | None -> [])

let session_info_of_json (json : json) =
  match (string_member "sessionId" json, string_member "cwd" json) with
  | Some session_id, Some cwd ->
      Ok
        {
          session_id;
          cwd;
          title = string_member "title" json;
          updated_at = string_member "updatedAt" json;
        }
  | _ -> Error "session info is missing sessionId or cwd"

let list_sessions_params ?cwd ?cursor () =
  obj
    ((match cwd with Some c -> [ ("cwd", str c) ] | None -> [])
    @ match cursor with Some c -> [ ("cursor", str c) ] | None -> [])

let list_sessions_result ~sessions ?next_cursor () =
  obj
    ([ ("sessions", list session_info_to_json sessions) ]
    @
    match next_cursor with
    | Some c -> [ ("nextCursor", str c) ]
    | None -> [])

let list_sessions_result_of_json (json : json) =
  match list_member "sessions" json with
  | None -> Error "session/list result is missing sessions"
  | Some sessions ->
      Result.map
        (fun sessions -> (sessions, string_member "nextCursor" json))
        (map_result session_info_of_json sessions)

let prompt_result ~stop_reason =
  obj [ ("stopReason", str (string_of_stop_reason stop_reason)) ]

type exit_status = Exited of int | Signaled of int | Unknown

(* POSIX names of the signals OCaml knows, keyed by signal number. Sys.sig*
   values are OCaml's own (negative) numbers, which is also what Eio
   reports. *)
let signal_names : (int, string) Hashtbl.t =
  Sys.
    [
      (sigabrt, "SIGABRT"); (sigalrm, "SIGALRM"); (sigbus, "SIGBUS");
      (sigchld, "SIGCHLD"); (sigcont, "SIGCONT"); (sigfpe, "SIGFPE");
      (sighup, "SIGHUP"); (sigill, "SIGILL"); (sigint, "SIGINT");
      (sigkill, "SIGKILL"); (sigpipe, "SIGPIPE"); (sigpoll, "SIGPOLL");
      (sigprof, "SIGPROF"); (sigquit, "SIGQUIT"); (sigsegv, "SIGSEGV");
      (sigstop, "SIGSTOP"); (sigsys, "SIGSYS"); (sigterm, "SIGTERM");
      (sigtrap, "SIGTRAP"); (sigtstp, "SIGTSTP"); (sigttin, "SIGTTIN");
      (sigttou, "SIGTTOU"); (sigurg, "SIGURG"); (sigusr1, "SIGUSR1");
      (sigusr2, "SIGUSR2"); (sigvtalrm, "SIGVTALRM"); (sigxcpu, "SIGXCPU");
      (sigxfsz, "SIGXFSZ");
    ]
  |> List.to_seq |> Hashtbl.of_seq

let signal_name signal =
  match Hashtbl.find_opt signal_names signal with
  | Some name -> name
  | None -> string_of_int signal

let terminal_exit_status = function
  | Exited code -> obj [ ("exitCode", int code) ]
  | Signaled signal -> obj [ ("signal", str (signal_name signal)) ]
  | Unknown -> obj []

let terminal_output_result ~output ~truncated ~exit_status =
  obj
    ([ ("output", str output); ("truncated", bool truncated) ]
    @
    match exit_status with
    | Some status -> [ ("exitStatus", terminal_exit_status status) ]
    | None -> [])

(* ------------------------------------------------------------------ *)
(* Small UUIDv4 helper                                                  *)
(* ------------------------------------------------------------------ *)

let uuid () =
  let rng = Random.State.make_self_init () in
  let bytes = Bytes.create 16 in
  for i = 0 to 15 do
    Bytes.set bytes i (Char.chr (Random.State.int rng 256))
  done;
  Bytes.set bytes 6
    (Char.chr ((Char.code (Bytes.get bytes 6) land 0x0f) lor 0x40));
  Bytes.set bytes 8
    (Char.chr ((Char.code (Bytes.get bytes 8) land 0x3f) lor 0x80));
  let hex = "0123456789abcdef" in
  let byte i = Char.code (Bytes.get bytes i) in
  let h i = hex.[byte i lsr 4] |> String.make 1 in
  let l i = hex.[byte i land 0x0f] |> String.make 1 in
  let b i = h i ^ l i in
  Printf.sprintf "%s%s%s%s-%s%s-%s%s-%s%s-%s%s%s%s%s%s"
    (b 0) (b 1) (b 2) (b 3) (b 4) (b 5) (b 6) (b 7) (b 8) (b 9)
    (b 10) (b 11) (b 12) (b 13) (b 14) (b 15)
