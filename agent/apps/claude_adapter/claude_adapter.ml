(** ACP agent that wraps a long-lived Claude Code process per session.

    agentd's server mode starts an adapter for each session; a host attached
    in relay mode may open several on one adapter, each with its own Claude
    (with --no-restart, as there, a Claude that exits by itself ends the
    adapter; one the adapter stops, for a closed session say, does not).
    The Claude child is created lazily on the first prompt and kept alive
    between turns, and across cancelled turns: cancelling interrupts the turn
    rather than killing Claude.

    When a tool needs approval (which depends on Claude's permission mode),
    Claude asks the adapter, and the adapter forwards the question to the
    client as [session/request_permission]: the user decides. *)

open Cmdliner

type claude = {
  mutable alive : bool;
  model : string option;  (** The model it was started with. *)
  write : string -> unit;
  close_stdin : unit -> unit;
  kill : unit -> unit;
      (** Our kill (a cancel past the grace, a stalled input, the session's
          end, a crash's leftover): Claude and, while it is the session's,
          everything in the session's cgroup. *)
  kill_alone : unit -> unit;
      (** Claude only, by its pid: a replaced Claude (a model switch) that
          does not end, whose session goes on with what it started. *)
  await : unit -> Eio.Process.exit_status;
}

type session = {
  id : string;
  cwd : string;
  claude_uuid : string;
  mcp_config : string;  (** Claude's --mcp-config file (0600), its MCP servers. *)
  mutable started : bool;
  mutable model : string option;
      (** The model its next turn runs on: a process on another one is
          replaced first (session/set_config_option). *)
  mutable proc : claude option;
  mutable cgroup : string option;
      (** Its cgroup ([session_cgroup]), once its first Claude has started:
          kept across Claude's restarts and model switches, removed when the
          session is closed. *)
  mutable busy : bool;
  mutable cancelled : bool;
  mutable turn : int;  (* Counts turns, to tell them apart. *)
  mutable pending :
    (Acp.stop_reason, Jsonrpc.Error.t) result Eio.Promise.u option;
      (* The running turn's outcome: a stop reason, or an error if Claude
         went away before finishing it. *)
}

type 'a ctx = {
  sw : Eio.Switch.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  interrupt_grace : float;
      (* How long an interrupted turn may take to end before Claude is
         killed instead. *)
  fs : Eio.Fs.dir_ty Eio.Path.t;
  mgr : 'a Eio.Process.mgr;
  claude_bin : string;
  permission_mode : string;
  model : string option;
  models : (string * string) list;
      (* The models to offer (id, name), from control (ABSCIND_MODELS). *)
  context_window : int;
  no_restart : bool;
      (* Relay mode: Claude exiting on its own ends the adapter, with its
         status, instead of a respawn at the next prompt. *)
  crashed : Eio.Process.exit_status -> unit;
  cgroups : string option;
      (* The adapter's cgroup, from agentd (ABSCIND_CGROUP), when usable
         ([usable_cgroup]): each session's Claude runs in a cgroup below. *)
  mutable ending : bool;
      (* From a crash with [no_restart], or from the end of [main]: the adapter
         kills its sessions and exits, and starts no Claude any more. *)
}

let sessions : (string, session) Hashtbl.t = Hashtbl.create 4

let get_session session_id =
  match Hashtbl.find_opt sessions session_id with
  | Some session -> Ok session
  | None -> Error (Acp.Error.session_not_found ~session_id)

(* Ends the running turn. Whether it was cancelled is decided here, and not when
   its fiber wakes: a session that is killed after a crash keeps the crash's
   error. *)
let resolve_pending session outcome =
  match session.pending with
  | None -> ()
  | Some resolver ->
      session.pending <- None;
      let outcome = if session.cancelled then Ok Acp.Cancelled else outcome in
      (try Eio.Promise.resolve resolver outcome with Invalid_argument _ -> ())

let send agent session update =
  Acp_agent.send_update agent ~session_id:session.id ~update

(* The options offered for a tool call. "Always allow" only when Claude
   suggested rules to remember and does not forbid it. *)
let permission_options ~always =
  [ { Acp.option_id = "allow"; name = "Allow"; kind = "allow_once" } ]
  @ (if always then
       [ { Acp.option_id = "always"; name = "Always allow"; kind = "allow_always" } ]
     else [])
  @ [ { Acp.option_id = "reject"; name = "Reject"; kind = "reject_once" } ]

(* Claude's suggested permission updates, kept to this Claude session:
   Claude usually suggests saving rules to [localSettings], which would write
   [.claude/settings.local.json] into the user's workspace. Rules are then
   forgotten when Claude restarts, and the user is asked again. *)
let for_this_session updates =
  List.map
    (function
      | `Assoc fields when List.mem_assoc "destination" fields ->
          `Assoc
            (List.map
               (fun (k, v) ->
                 if k = "destination" then (k, `String "session") else (k, v))
               fields)
      | update -> update)
    updates

(* Claude asks whether a tool may run: ask the client, and pass its answer
   back to Claude. This runs in its own fiber, since the user may take a
   while and Claude's output must keep being read meanwhile. *)
let forward_permission agent ctx session claude ~request_id ~tool_name ~input
    ~tool_use_id ~suggestions ~suppress_always =
  let always = suggestions <> [] && not suppress_always in
  Eio.Fiber.fork ~sw:ctx.sw (fun () ->
      let tool_call =
        Acp.obj
          [
            ("toolCallId", Acp.str (Option.value tool_use_id ~default:request_id));
            ("title", Acp.str (Claude_stream.tool_title tool_name input));
            ("kind", Acp.str (Claude_stream.tool_kind tool_name));
            ("status", Acp.str "pending");
            ("rawInput", input);
          ]
      in
      let decision =
        match
          Acp_agent.request_permission agent ~session_id:session.id ~tool_call
            ~options:(permission_options ~always)
        with
        | Some "allow" -> `Allow input
        | Some "always" when always ->
            `Allow_always (input, for_this_session suggestions)
        | Some _ -> `Deny "The user rejected this tool call."
        | None -> `Deny "The permission request was cancelled."
      in
      let response = Claude_stream.permission_response ~request_id decision in
      try claude.write (Yojson.Safe.to_string response ^ "\n")
      with
      | Eio.Cancel.Cancelled _ as e -> raise e
      | exn ->
        (* Claude is gone, or was replaced; the answer no longer matters. *)
        Logs.warn (fun m ->
            m "could not answer Claude's permission request: %s"
              (Printexc.to_string exn)))

(* Claude's content as session/update notifications, the same for the live
   stream and for a replayed transcript: an assistant's message, and a
   user's, which carries the tools' results ([user_text] is for its own
   text, sent only in a replay: live, the client has it). *)
let send_assistant_content agent session =
  List.iter (function
    | Claude_stream.Text text -> send agent session (Acp.agent_message_chunk ~text)
    | Claude_stream.Thinking text -> send agent session (Acp.agent_thought_chunk ~text)
    | Claude_stream.Tool_use { id; name; input } ->
        send agent session
          (Acp.tool_call ~tool_call_id:id ~title:(Claude_stream.tool_title name input) ~name
             ~kind:(Claude_stream.tool_kind name) ~status:"in_progress" ~raw_input:input ())
    | Claude_stream.Tool_result _ | Claude_stream.Other _ -> ())

let send_user_content agent session ~user_text =
  List.iter (function
    | Claude_stream.Tool_result { tool_use_id; content; is_error } ->
        send agent session
          (Acp.tool_call_update ~tool_call_id:tool_use_id
             ~status:(if is_error then "failed" else "completed")
             ~content:[ Acp.tool_call_content content ] ())
    | Claude_stream.Text text -> user_text text
    | Claude_stream.Thinking _ | Claude_stream.Tool_use _ | Claude_stream.Other _ -> ())

let handle_stream_event agent ctx session claude json =
  match Claude_stream.of_json json with
  | Claude_stream.System_init _ -> ()
  | Claude_stream.Assistant { content; _ } -> send_assistant_content agent session content
  | Claude_stream.User { content; _ } -> send_user_content agent session ~user_text:ignore content
  | Claude_stream.Result
      { subtype; is_error; result; total_cost_usd; usage; _ } ->
      (match usage with
      | Some usage ->
          let used = Claude_stream.usage_used usage in
          let cost =
            Option.map (fun amount -> (amount, "USD")) total_cost_usd
          in
          send agent session
            (Acp.usage_update ~used ~size:ctx.context_window ?cost ())
      | None -> ());
      (match (is_error, result) with
      | true, Some text when not session.cancelled ->
          send agent session
            (Acp.agent_message_chunk ~text:("Claude error: " ^ text))
      | _ -> ());
      resolve_pending session
        (Ok (Claude_stream.stop_reason_of_result ~subtype ~is_error))
  | Claude_stream.Permission_request
      { request_id; tool_name; input; tool_use_id; suggestions; suppress_always }
    ->
      forward_permission agent ctx session claude ~request_id ~tool_name ~input
        ~tool_use_id ~suggestions ~suppress_always
  | Claude_stream.Control_cancel _ ->
      (* Claude stopped waiting (e.g. the turn was interrupted). The client's
         request stays pending until it answers or the turn's cancellation
         reaches it; the answer will then be ignored by Claude. *)
      ()
  | Claude_stream.Rate_limit _ -> ()
  | Claude_stream.Unknown _ -> ()

(* --- Each session's cgroup (5czy1k4d) ---------------------------------------

   With cgroups on, agentd starts the adapter in a cgroup of its own,
   given as ABSCIND_CGROUP, where the agent's user may make cgroups. Each
   session gets one below it, [session-M], made at its first Claude and
   kept across Claude's restarts and model switches; Claude enters it
   before its first instruction ([enter-cgroup]), and so everything Claude
   starts is in it, a tool that left Claude's process group included.
   What empties a session's cgroup, Claude and all it started: our kills
   of Claude (a cancel past the grace, a stalled input), a crash (Claude
   ending on its own while it is the session's), and the session's end
   (closed, deleted, the adapter's), which also removes it. Not a model
   switch: the session goes on, and so do its tools (a server started in
   an earlier turn, say); the old Claude is asked to end, and killed alone
   (by its pid) if it does not. A cleanup, not a boundary: a tool can move
   itself to another cgroup of the adapter's, and then lives until the
   adapter's own cgroup is killed. *)

(* ABSCIND_CGROUP, if we are in that cgroup and may write it: else off,
   logged. *)
let usable_cgroup () =
  match Sys.getenv_opt "ABSCIND_CGROUP" with
  | None | Some "" -> None
  | Some dir -> (
      let off why =
        Logs.warn (fun m -> m "session cgroups: off (%s): %s" dir why);
        None
      in
      let own =
        match In_channel.with_open_bin "/proc/self/cgroup" In_channel.input_all with
        | s -> (
            match String.trim s with
            | "0::/" -> Some Cgroup.root
            | s when String.starts_with ~prefix:"0::/" s -> Some (Cgroup.root ^ String.sub s 3 (String.length s - 3))
            | _ -> None)
        | exception Sys_error _ -> None
      in
      if own <> Some dir then off ("we are in " ^ Option.value own ~default:"an unknown cgroup")
      else
        match
          Unix.access (Filename.concat dir "cgroup.procs") [ Unix.W_OK ];
          Unix.access dir [ Unix.W_OK ]
        with
        | () ->
            Logs.info (fun m -> m "session cgroups: on, below %s" dir);
            Some dir
        | exception Unix.Unix_error (e, _, _) -> off (Unix.error_message e))

let next_session_cgroup = ref 0

(* What is in the cgroup killed, and waited for (at most 2 s). *)
let empty_cgroup dir =
  (match Cgroup.populated dir with
  | Ok false -> ()
  | _ -> ( match Cgroup.kill dir with Ok () -> () | Error e -> Logs.warn (fun m -> m "session cgroups: %s" e)));
  if not (Cgroup.wait_empty ~sleep:Eio_unix.sleep ~timeout:2.0 dir) then
    Logs.warn (fun m -> m "session cgroups: %s still populated 2 s after its kill" dir)

(* The session's cgroup, as it is (what runs there goes on), or made:
   session-M, the next M free. [Error] if none can be made (the adapter's
   bound of 64 cgroups, say): Claude is not started outside it. *)
let session_cgroup ctx session =
  match (ctx.cgroups, session.cgroup) with
  | None, _ -> Ok None
  | Some _, Some dir -> Ok (Some dir)
  | Some parent, None ->
      let rec make tries =
        incr next_session_cgroup;
        let dir = Filename.concat parent (Printf.sprintf "session-%d" !next_session_cgroup) in
        match Cgroup.make dir with
        | Ok () ->
            session.cgroup <- Some dir;
            Ok (Some dir)
        | Error `Exists when tries > 0 -> make (tries - 1)
        | Error `Exists -> Error "the session's cgroup: no free name"
        | Error (`Failed e) -> Error ("the session's cgroup: " ^ e)
      in
      make 64

(* At the session's end: all in it killed, then it is removed, with what
   was made below it. Failures logged. *)
let remove_session_cgroup session =
  Option.iter
    (fun dir ->
      session.cgroup <- None;
      empty_cgroup dir;
      (match Cgroup.clean_below dir with
      | Ok () -> ()
      | Error l -> Logs.warn (fun m -> m "session cgroups: below %s: %s" dir (String.concat "; " l)));
      match Cgroup.remove dir with Ok () -> () | Error e -> Logs.warn (fun m -> m "session cgroups: %s" e))
    session.cgroup

(* claude_adapter enter-cgroup DIR -- PROGRAM ARGS (internal): moves itself
   into DIR, then executes PROGRAM, which so starts inside it. Any failure:
   a line on stderr, exit 125, nothing executed. Handled before Cmdliner. *)
let enter_cgroup () =
  match Array.to_list Sys.argv with
  | _ :: "enter-cgroup" :: dir :: "--" :: (program :: _ as argv) -> (
      let fail message =
        prerr_endline ("claude_adapter enter-cgroup: " ^ message);
        exit 125
      in
      (match Cgroup.enter dir with Ok () -> () | Error e -> fail e);
      try Unix.execvp program (Array.of_list argv)
      with Unix.Unix_error (e, _, _) -> fail (program ^ ": " ^ Unix.error_message e))
  | _ :: "enter-cgroup" :: _ ->
      prerr_endline "usage: claude_adapter enter-cgroup DIR -- PROGRAM [ARGS]";
      exit 125
  | _ -> ()

let self_exe () = try Unix.realpath Sys.executable_name with Unix.Unix_error _ -> Sys.executable_name

(* Our environment but ABSCIND_CGROUP, which is for us, not Claude. *)
let claude_env () =
  Array.of_list
    (List.filter (fun kv -> not (String.starts_with ~prefix:"ABSCIND_CGROUP=" kv)) (Array.to_list (Unix.environment ())))

(* Its status, once it has ended: it is killed after 5 s. *)
let await_or_kill ctx claude =
  match Eio.Time.with_timeout_exn ctx.clock 5. claude.await with
  | status -> status
  | exception Eio.Time.Timeout ->
      (try claude.kill () with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
      claude.await ()

let start_claude agent ctx session =
  match session_cgroup ctx session with
  | Error e -> Error e
  | Ok cgroup ->
  let child_in, parent_out = Eio.Process.pipe ~sw:ctx.sw ctx.mgr in
  let parent_in, child_out = Eio.Process.pipe ~sw:ctx.sw ctx.mgr in
  let args =
    [
      ctx.claude_bin;
      "-p";
      "--input-format";
      "stream-json";
      "--output-format";
      "stream-json";
      "--verbose";
    ]
    @
    (if session.started then [ "--resume"; session.claude_uuid ]
     else [ "--session-id"; session.claude_uuid ])
    (* Only the session's MCP servers: none from the workspace or the
       user's configuration. *)
    @ [ "--mcp-config"; session.mcp_config; "--strict-mcp-config" ]
    @ [ "--permission-mode"; ctx.permission_mode ]
    (* Send permission prompts to us, on stdout, as [can_use_tool] control
       requests (as the Agent SDK does). Without it, Claude in [-p] mode
       refuses anything that would need approval, on its own. *)
    @ [ "--permission-prompt-tool"; "stdio" ]
    (* One argument: the value can never be read as a flag. *)
    @ (match session.model with Some model -> [ "--model=" ^ model ] | None -> [])
  in
  (* In the session's cgroup, through the wrapper, which executes Claude:
     the process is Claude's. *)
  let args = match cgroup with Some dir -> [ self_exe (); "enter-cgroup"; dir; "--" ] @ args | None -> args in
  try
    let proc =
      Eio.Process.spawn ~sw:ctx.sw ctx.mgr
        ~cwd:(Eio.Path.( / ) ctx.fs session.cwd)
        ~env:(claude_env ()) ~stdin:child_in ~stdout:child_out args
    in
    (* Claude, by its cgroup when it has one: all it started goes too. By
       its pidfd otherwise, or if that fails, or once another Claude has
       the session (and so the cgroup): a late kill of this one must not
       reach it. [session.proc = None] counts as this one's: our kills
       clear it before killing (kill_session, a crash's), and no other
       Claude has been started yet (one would be [session.proc]); a
       replaced Claude, the one case where it is not, is killed alone. *)
    let me = ref None in
    let kill_alone () = Eio.Process.signal proc Sys.sigkill in
    let kill () =
      let the_sessions = match (session.proc, !me) with None, _ -> true | Some c, Some m -> c == m | Some _, None -> false in
      match cgroup with
      | Some dir when the_sessions -> (
          match Cgroup.kill dir with
          | Ok () -> ()
          | Error e ->
              Logs.warn (fun m -> m "session cgroups: %s; killing Claude by its pid" e);
              kill_alone ())
      | _ -> kill_alone ()
    in
    (* Claude has its own copies of these ends. Closing ours means its exit
       gives the reader below an end of file, so the turn ends and the next
       prompt respawns it. *)
    Eio.Flow.close child_in;
    Eio.Flow.close child_out;
    (* Prompts, interrupts and permission answers are written from
       different fibers, a line at a time, cancellably, with a deadline on
       each piece (yayq552c). A Claude that takes nothing of its input for
       30 s, or whose input holds half a line (a write cut off), can do
       nothing more: it is killed, as relay mode kills an agent that does
       not read, and the next prompt starts another with --resume. Killed
       as a cancel does ([kill]: by its cgroup, or its pid). Claude shares
       the adapter's process group, which agentd kills whole when the
       adapter goes (C9), and a group of its own would escape that. *)
    let writer =
      Jsonrpc.Line_writer.create ~clock:ctx.clock (fun text -> Eio.Flow.copy_string text parent_out)
    in
    let claude =
      {
        alive = true;
        model = session.model;
        write =
          (fun text ->
            match Jsonrpc.Line_writer.write writer text with
            | () -> ()
            | exception ((Jsonrpc.Stalled | Jsonrpc.Line_writer.Broken) as exn) ->
                Logs.warn (fun m ->
                    m "session %s: Claude took nothing of its input for 30 s, or holds half a line: killing it"
                      session.id);
                (try kill () with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
                raise exn);
        close_stdin = (fun () -> Eio.Flow.close parent_out);
        kill;
        kill_alone;
        await = (fun () -> Eio.Process.await proc);
      }
    in
    me := Some claude;
    session.proc <- Some claude;
    session.started <- true;
    (* Whether this process is still the session's. After a cancel, the
       session may already have a new one while this reader is still
       draining the old one's output: from then on, this reader must leave
       the session (and the new turn) alone. *)
    let current () =
      match session.proc with Some c -> c == claude | None -> false
    in
    let gone reason =
      claude.alive <- false;
      if current () then (
        session.proc <- None;
        (* Not killed by us (that clears [session.proc] first): a crash. The
           adapter ends from here on, before the client has the turn's error
           and can prompt again. Its output has ended, and it may not have: it
           has 5 s for that. *)
        if ctx.no_restart then (
          ctx.ending <- true;
          Eio.Fiber.fork ~sw:ctx.sw (fun () ->
              ctx.crashed (await_or_kill ctx claude)))
        else
          (* What the crashed Claude started goes with it, before the turn's
             error lets the client prompt again: a next Claude is not in the
             cgroup yet. (With [no_restart] the adapter ends, and the session
             with it, once Claude's status is known: not killed before.) *)
          Option.iter empty_cgroup cgroup;
        resolve_pending session
          (Error
             (Jsonrpc.Error.internal_error
                ("Claude exited before the end of the turn" ^ reason))));
      (try Eio.Flow.close parent_out with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
      (try Eio.Flow.close parent_in with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ())
    in
    Eio.Fiber.fork_daemon ~sw:ctx.sw (fun () ->
        let reader = Eio.Buf_read.of_flow ~max_size:(8 * 1024 * 1024) parent_in in
        let rec loop () =
          match Eio.Buf_read.line reader with
          | line ->
              if String.trim line <> "" && current () then (
                match Yojson.Safe.from_string line with
                | json -> handle_stream_event agent ctx session claude json
                | exception Yojson.Json_error message ->
                    Logs.warn (fun m -> m "invalid Claude stream JSON: %s" message));
              loop ()
          | exception End_of_file ->
              gone "";
              `Stop_daemon
          | exception (Eio.Cancel.Cancelled _ as e) -> raise e
          | exception exn ->
              Logs.warn (fun m ->
                  m "Claude stdout reader stopped: %s" (Printexc.to_string exn));
              gone (": " ^ Printexc.to_string exn);
              `Stop_daemon
        in
        loop ());
    Ok claude
  with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | exn ->
    (* The four ends belong to the adapter's switch, which lasts: closed
       here, or each failed spawn would keep them until the adapter exits
       (zn6y2cme). Best effort: some may be closed already. *)
    List.iter
      (fun close -> try close () with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ())
      [
        (fun () -> Eio.Flow.close child_in);
        (fun () -> Eio.Flow.close child_out);
        (fun () -> Eio.Flow.close parent_in);
        (fun () -> Eio.Flow.close parent_out);
      ];
    Error (Printf.sprintf "failed to spawn %s: %s" ctx.claude_bin (Printexc.to_string exn))

let spawn_claude agent ctx session =
  if ctx.ending then Error "the adapter is ending" else start_claude agent ctx session

(* The session's process, started if there is none, or replaced if it runs
   another model than the session's: between turns, so the conversation
   goes on, through --resume. The old one is asked to end (its stdin
   closed: it saves the session) and killed alone after 5 s: what it
   started, in the session's cgroup, goes on with the session. *)
let ensure_claude agent ctx session =
  match session.proc with
  | Some claude when claude.alive && claude.model = session.model -> Ok claude
  | Some claude when claude.alive ->
      (* Ours, not a crash: [session.proc] cleared first. *)
      claude.alive <- false;
      session.proc <- None;
      (try claude.close_stdin () with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
      (match Eio.Time.with_timeout_exn ctx.clock 5. claude.await with
      | _ -> ()
      | exception Eio.Time.Timeout -> ( try claude.kill_alone () with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ()));
      Logs.info (fun m ->
          m "session %s: model %s, from the next turn" session.id
            (Option.value session.model ~default:"(Claude's default)"));
      spawn_claude agent ctx session
  | _ -> spawn_claude agent ctx session

let prompt_text prompt =
  prompt
  |> List.filter_map (function Acp.Text text -> Some text | _ -> None)
  |> String.concat "\n\n"

let run_prompt agent ctx session prompt =
  let text = prompt_text prompt in
  if session.busy then Error (Jsonrpc.Error.internal_error "session busy")
  else if String.trim text = "" then
    Error (Jsonrpc.Error.invalid_params "prompt contains no text content")
  else (
    session.busy <- true;
    session.cancelled <- false;
    session.turn <- session.turn + 1;
    Fun.protect
      ~finally:(fun () -> session.busy <- false)
      (fun () ->
        match ensure_claude agent ctx session with
        | Error message -> Error (Jsonrpc.Error.internal_error message)
        (* Cancelled while Claude was being started or replaced (up to
           5 s): there is no turn to interrupt yet, so none is started
           (C10). *)
        | Ok _ when session.cancelled -> Ok Acp.Cancelled
        | Ok claude ->
            let promise, resolver = Eio.Promise.create () in
            session.pending <- Some resolver;
            let input =
              Yojson.Safe.to_string (Claude_stream.user_message text) ^ "\n"
            in
            let write_result =
              try
                claude.write input;
                Ok ()
              with
              | Eio.Cancel.Cancelled _ as e -> raise e
              | exn ->
                Error
                  (Printf.sprintf "failed to write to Claude: %s"
                     (Printexc.to_string exn))
            in
            match write_result with
            | Error message ->
                session.pending <- None;
                Error (Jsonrpc.Error.internal_error message)
            | Ok () ->
                (* Once written, the turn is Claude's: a cancel interrupts
                   it (cancel_turn, which kills Claude past the grace),
                   and we wait for its end, so that its result is never
                   taken for the next turn's (C10). *)
                let outcome = Eio.Promise.await promise in
                session.pending <- None;
                outcome))

let kill_session session =
  session.cancelled <- true;
  resolve_pending session (Ok Acp.Cancelled);
  match session.proc with
  | None -> ()
  | Some claude ->
      claude.alive <- false;
      session.proc <- None;
      (try claude.close_stdin () with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
      (try claude.kill () with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ())

(* ACP's MCP servers in Claude's format ({"mcpServers": {name: ...}}):
   stdio ({name, command, args, env: [{name, value}]}), http and sse
   ({type, name, url, headers: [{name, value}]}). Others (acp, which we do
   not advertise) are left out. Values (env, headers) may be secrets: they
   go to the file only, never to a log. *)
let claude_mcp_config servers =
  let member = Acp.member in
  let pairs k s =
    match member k s with
    | Some (`List l) ->
        `Assoc
          (List.filter_map
             (fun p ->
               match (member "name" p, member "value" p) with
               | Some (`String n), Some (`String v) -> Some (n, `String v)
               | _ -> None)
             l)
    | _ -> `Assoc []
  in
  let entries =
    List.filter_map
      (fun s ->
        match (member "name" s, member "type" s, member "command" s, member "url" s) with
        | Some (`String name), (None | Some (`String "stdio")), Some (`String command), _ ->
            Some
              ( name,
                `Assoc
                  [
                    ("type", `String "stdio");
                    ("command", `String command);
                    ("args", Option.value (member "args" s) ~default:(`List []));
                    ("env", pairs "env" s);
                  ] )
        | Some (`String name), Some (`String (("http" | "sse") as kind)), _, Some (`String url) ->
            Some (name, `Assoc [ ("type", `String kind); ("url", `String url); ("headers", pairs "headers" s) ])
        | Some (`String name), _, _, _ ->
            Logs.warn (fun m -> m "MCP server %S: unsupported type, left out" name);
            None
        | _ -> None)
      servers
  in
  `Assoc [ ("mcpServers", `Assoc entries) ]

let write_mcp_config servers =
  (* Filename.temp_file creates it 0600. *)
  let path = Filename.temp_file "claude-mcp-" ".json" in
  Out_channel.with_open_bin path (fun oc ->
      output_string oc (Yojson.Safe.to_string (claude_mcp_config servers)));
  path

let remove_mcp_config session = try Sys.remove session.mcp_config with Sys_error _ -> ()

(* The session's end (closed, deleted, or the adapter's): its Claude killed,
   its cgroup and its --mcp-config file removed. *)
let end_session session =
  kill_session session;
  remove_session_cgroup session;
  remove_mcp_config session

(* --- Reopening a session (session/load, session/resume) -------------------

   A session's ACP id is its Claude session id, so the id alone finds
   Claude's transcript, in Claude's own store (on the sandbox's agent-state
   volume): reopening needs nothing else kept. Both methods register the
   session as started, so that the next prompt runs [claude --resume ID]:
   Claude keeps its own context, and nothing starts from scratch. load also
   replays the conversation to the client from the transcript, which costs
   no model tokens. *)

let claude_dir () =
  match Sys.getenv_opt "CLAUDE_CONFIG_DIR" with
  | Some d when d <> "" -> d
  | _ -> Filename.concat (Option.value (Sys.getenv_opt "HOME") ~default:"/") ".claude"

(* Session ids are uuids: anything else is no session of ours (and never
   reaches a path). *)
let valid_uuid id =
  String.length id = 36
  && String.to_seqi id
     |> Seq.for_all (fun (i, c) ->
            match (i, c) with
            | (8 | 13 | 18 | 23), '-' -> true
            | (8 | 13 | 18 | 23), _ -> false
            | _, ('0' .. '9' | 'a' .. 'f' | 'A' .. 'F') -> true
            | _ -> false)

(* The directory a transcript's session ran in (its lines carry it). *)
let transcript_cwd path =
  In_channel.with_open_bin path (fun ic ->
      let rec loop () =
        match In_channel.input_line ic with
        | None -> None
        | Some line -> (
            match Yojson.Safe.from_string line with
            | json -> ( match Acp.string_member "cwd" json with Some c -> Some c | None -> loop ())
            | exception (Eio.Cancel.Cancelled _ as e) -> raise e
            | exception _ -> loop ())
      in
      loop ())

(* Claude keeps a session's transcript in projects/<its directory>/<id>.jsonl. *)
let find_transcript id =
  let projects = Filename.concat (claude_dir ()) "projects" in
  match Sys.readdir projects with
  | dirs ->
      Array.to_list dirs
      |> List.find_map (fun d ->
             let path = Filename.concat (Filename.concat projects d) (id ^ ".jsonl") in
             if Sys.file_exists path then Some path else None)
  | exception Sys_error _ -> None

(* The transcript, as the session/update notifications the live session
   sent: the user's messages, the agent's text and thinking, its tool calls
   and their results. Subagents' and meta entries are left out. *)
let replay agent session path =
  let member = Acp.member in
  let replay_line json =
    if member "isSidechain" json = Some (`Bool true) || member "isMeta" json = Some (`Bool true) then ()
    else
      match (Acp.string_member "type" json, member "message" json) with
      | Some "user", Some m -> (
          let user_text text = send agent session (Acp.user_message_chunk ~text) in
          match member "content" m with
          | Some (`String text) -> user_text text
          | content -> send_user_content agent session ~user_text (Claude_stream.content_list content))
      | Some "assistant", Some m ->
          send_assistant_content agent session (Claude_stream.content_list (member "content" m))
      | _ -> ()
  in
  In_channel.with_open_bin path (fun ic ->
      let rec loop () =
        match In_channel.input_line ic with
        | None -> ()
        | Some line ->
            (match Yojson.Safe.from_string line with json -> replay_line json | exception (Eio.Cancel.Cancelled _ as e) -> raise e | exception _ -> ());
            loop ()
      in
      loop ())

let new_session_record ~id ~cwd ~mcp_servers ~started ~model =
  {
    id;
    cwd;
    claude_uuid = id;
    mcp_config = write_mcp_config mcp_servers;
    started;
    model;
    proc = None;
    cgroup = None;
    busy = false;
    cancelled = false;
    turn = 0;
    pending = None;
  }

let reopen_session agent ~model ~replay:with_replay ~session_id ~cwd ~mcp_servers =
  let not_found () =
    Error (Acp.Error.resource_not_found ~data:(`Assoc [ ("sessionId", `String session_id) ]) "no such session")
  in
  (* Claude finds a session by directory: [--resume] fails elsewhere, at the
     first prompt. Better refuse the reopen, where the client can tell. *)
  let wrong_cwd recorded =
    Error
      (Jsonrpc.Error.invalid_params
         ~data:(`Assoc [ ("cwd", `String recorded) ])
         (Printf.sprintf "the session ran in %s, not %s" recorded cwd))
  in
  if not (valid_uuid session_id) then not_found ()
  else
    match (Hashtbl.find_opt sessions session_id, find_transcript session_id) with
    | Some session, _ when session.cwd <> cwd -> wrong_cwd session.cwd
    | Some session, _ when with_replay && session.busy ->
        (* Its transcript is being written: the replay would interleave with
           the turn's updates. *)
        Error (Jsonrpc.Error.invalid_request "a turn is in progress: load it once the turn has ended")
    | None, Some transcript
      when (match transcript_cwd transcript with Some c -> c <> cwd | None -> false) ->
        wrong_cwd (Option.get (transcript_cwd transcript))
    | Some session, transcript ->
        (* Still live (a new host, the same adapter): keep its Claude, and
           its MCP servers for a later start. *)
        Out_channel.with_open_bin session.mcp_config (fun oc ->
            output_string oc (Yojson.Safe.to_string (claude_mcp_config mcp_servers)));
        if with_replay then Option.iter (replay agent session) transcript;
        Ok ()
    | None, Some transcript ->
        let session = new_session_record ~id:session_id ~cwd ~mcp_servers ~started:true ~model in
        Hashtbl.replace sessions session_id session;
        if with_replay then replay agent session transcript;
        Ok ()
    | None, None -> not_found ()

let next_interrupt = ref 0

(* Cancels the running turn. Claude is asked to interrupt it, which keeps
   the process, and its context, for the next turn. If the turn has not
   ended after [ctx.interrupt_grace], Claude is killed instead (the next
   prompt then starts a new one with [--resume]). *)
let cancel_turn ctx session =
  session.cancelled <- true;
  match (session.pending, session.proc) with
  | Some _, Some claude when claude.alive -> (
      let turn = session.turn in
      incr next_interrupt;
      let request =
        Claude_stream.interrupt_request
          ~request_id:(Printf.sprintf "interrupt-%d" !next_interrupt)
      in
      match claude.write (Yojson.Safe.to_string request ^ "\n") with
      | () ->
          Eio.Fiber.fork ~sw:ctx.sw (fun () ->
              Eio.Time.sleep ctx.clock ctx.interrupt_grace;
              if session.turn = turn && Option.is_some session.pending then (
                Logs.warn (fun m ->
                    m "Claude did not end the interrupted turn; killing it");
                kill_session session))
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception exn ->
          Logs.warn (fun m ->
              m "could not interrupt Claude: %s" (Printexc.to_string exn));
          kill_session session)
  | _ -> ()

(* ABSCIND_MODELS: [[{"id", "name"}...]], set by control from the agent's
   list (its aliases, then its API's models). *)
let models_of_env () =
  let printable s = s <> "" && String.length s <= 200 && String.for_all (fun c -> c >= ' ' && c <> '\127') s in
  match Option.map Yojson.Safe.from_string (Sys.getenv_opt "ABSCIND_MODELS") with
  | Some (`List l) ->
      List.filter_map
        (function
          | `Assoc f -> (
              match (List.assoc_opt "id" f, List.assoc_opt "name" f) with
              | Some (`String id), Some (`String name) when printable id && printable name -> Some (id, name)
              | Some (`String id), _ when printable id -> Some (id, id)
              | _ -> None)
          | _ -> None)
        l
  | _ | (exception Yojson.Json_error _) -> []

(* The session's one config option: its model, an ACP select. The current
   one is offered even when it is not on the list. *)
let model_option ctx (session : session) =
  let current = Option.value session.model ~default:"default" in
  let values = if List.mem_assoc current ctx.models then ctx.models else ctx.models @ [ (current, current) ] in
  `Assoc
    [
      ("id", `String "model");
      ("name", `String "Model");
      ("category", `String "model");
      ("type", `String "select");
      ("currentValue", `String current);
      ("options", `List (List.map (fun (v, n) -> `Assoc [ ("value", `String v); ("name", `String n) ]) values));
    ]

let main claude_bin permission_mode model context_window interrupt_grace no_restart =
  Logs.set_reporter (Log_text.reporter ());
  Logs.set_level (Some Logs.Info);
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let input =
    Eio.Buf_read.of_flow ~max_size:(8 * 1024 * 1024) (Eio.Stdenv.stdin env)
  in
  let write text = Eio.Flow.copy_string text (Eio.Stdenv.stdout env) in
  let crashed, set_crashed = Eio.Promise.create () in
  let ctx =
    {
      sw;
      clock;
      interrupt_grace;
      fs = Eio.Stdenv.fs env;
      mgr = Eio.Stdenv.process_mgr env;
      claude_bin;
      permission_mode;
      model;
      models = models_of_env ();
      context_window;
      no_restart;
      crashed =
        (fun status -> try Eio.Promise.resolve set_crashed status with Invalid_argument _ -> ());
      cgroups = usable_cgroup ();
      ending = false;
    }
  in
  let agent_ref = ref None in
  let current_agent () =
    match !agent_ref with
    | Some agent -> agent
    | None -> failwith "agent not initialized"
  in
  let handlers =
    {
      Acp_agent.on_new_session =
        (fun ~cwd ~additional_directories:_ ~mcp_servers ~system_prompt:_ ->
          (* The ACP id is Claude's session id (see reopen_session). *)
          let id = Acp.uuid () in
          Hashtbl.replace sessions id (new_session_record ~id ~cwd ~mcp_servers ~started:false ~model:ctx.model);
          Ok id);
      on_load_session =
        (fun ~session_id ~cwd ~mcp_servers ->
          reopen_session (current_agent ()) ~model:ctx.model ~replay:true ~session_id ~cwd ~mcp_servers);
      on_resume_session =
        (fun ~session_id ~cwd ~mcp_servers ->
          reopen_session (current_agent ()) ~model:ctx.model ~replay:false ~session_id ~cwd ~mcp_servers);
      on_prompt =
        (fun ~session_id ~prompt ->
          Result.bind (get_session session_id) (fun session ->
              run_prompt (current_agent ()) ctx session prompt));
      on_cancel =
        (fun ~session_id ->
          match Hashtbl.find_opt sessions session_id with
          | Some session -> cancel_turn ctx session
          | None -> ());
      on_close =
        (fun ~session_id ->
          match Hashtbl.find_opt sessions session_id with
          | Some session ->
              end_session session;
              Hashtbl.remove sessions session_id
          | None -> ());
      on_delete =
        (fun ~session_id ->
          match Hashtbl.find_opt sessions session_id with
          | Some session ->
              end_session session;
              Hashtbl.remove sessions session_id
          | None -> ());
      on_list =
        (fun () ->
          Hashtbl.fold
            (fun _ (session : session) acc ->
              { Acp.session_id = session.id; cwd = session.cwd; title = None;
                updated_at = None }
              :: acc)
            sessions []);
      on_config_options =
        (fun ~session_id ->
          match Hashtbl.find_opt sessions session_id with Some s -> [ model_option ctx s ] | None -> []);
      on_set_config_option =
        (fun ~session_id ~config_id ~value ->
          Result.bind (get_session session_id) (fun session ->
              match (config_id, value) with
              | "model", `String v
                when v <> "" && v.[0] <> '-' && String.length v <= 200
                     && String.for_all (fun c -> c > ' ' && c <> '\127') v ->
                  (* From the next turn (ensure_claude). "default" is no
                     --model at all: Claude Code's own default. *)
                  session.model <- (if v = "default" then None else Some v);
                  let options = [ model_option ctx session ] in
                  Acp_agent.send_update (current_agent ()) ~session_id
                    ~update:(Acp.obj [ ("sessionUpdate", `String "config_option_update"); ("configOptions", `List options) ]);
                  Ok options
              | "model", _ -> Error (Jsonrpc.Error.invalid_params "model: a model name")
              | _ -> Error (Jsonrpc.Error.invalid_params ("no config option " ^ config_id))));
    }
  in
  let agent =
    Acp_agent.create ~sw ~clock ~input ~write
      ~agent_info:
        (Acp.obj
           [ ("name", `String "claude-adapter"); ("version", `String "0.1.0") ])
      ~capabilities:
        (Acp.agent_capabilities ~session_close:true ~session_list:true ~mcp_http:true ~mcp_sse:true
           ~load_session:true ~session_resume:true ())
      ~handlers
  in
  agent_ref := Some agent;
  (* Stop on a signal, or when agentd goes away (its end of our stdin
     closes): either way, Claude processes must not outlive us.

     A signal handler may run in the middle of anything, so it only records
     the signal and wakes this fiber, which does the actual shutdown (the
     pattern Eio recommends). *)
  let stop = ref false in
  let stop_requested = Eio.Condition.create () in
  let on_signal _ =
    stop := true;
    Eio.Condition.broadcast stop_requested
  in
  Sys.set_signal Sys.sigterm (Sys.Signal_handle on_signal);
  Sys.set_signal Sys.sigint (Sys.Signal_handle on_signal);
  let code =
    Eio.Fiber.any
      [
        (fun () ->
          Eio.Condition.loop_no_mutex stop_requested (fun () ->
              if !stop then Some 0 else None));
        (fun () ->
          Acp_agent.await_closed agent;
          0);
        (fun () ->
          let status = Eio.Promise.await crashed in
          Logs.err (fun m -> m "Claude exited on its own; not restarting it (--no-restart)");
          match status with `Exited c -> if c = 0 then 1 else c | `Signaled s -> 128 + Acp.signal_number s);
      ]
  in
  ctx.ending <- true;
  Hashtbl.iter
    (fun _ session -> end_session session)
    sessions;
  (* The turns' answers, the crashed one's error among them, and what is queued
     for agentd go out before we exit, if it still reads. *)
  ignore (Acp_agent.settle ~timeout:2.0 agent);
  exit code

let claude_bin =
  Arg.value
    (Arg.opt Arg.string
       (Option.value (Sys.getenv_opt "CLAUDE_BIN") ~default:"claude")
       (Arg.info [ "claude-bin" ] ~docv:"PATH"
          ~doc:"Claude Code executable (default: $CLAUDE_BIN or claude)."))

let permission_mode =
  Arg.value
    (Arg.opt Arg.string
       (Option.value (Sys.getenv_opt "CLAUDE_PERMISSION_MODE")
          ~default:"acceptEdits")
       (Arg.info [ "permission-mode" ] ~docv:"MODE"
          ~doc:"Claude permission mode (default: $CLAUDE_PERMISSION_MODE)."))

let model =
  Arg.value
    (Arg.opt (Arg.some Arg.string) (Sys.getenv_opt "CLAUDE_MODEL")
       (Arg.info [ "model" ] ~docv:"MODEL" ~doc:"Optional Claude model."))

let context_window =
  Arg.value
    (Arg.opt Arg.int
       (Option.value
          (Option.bind (Sys.getenv_opt "CLAUDE_CONTEXT_WINDOW") int_of_string_opt)
          ~default:200000)
       (Arg.info [ "context-window" ] ~docv:"TOKENS"
          ~doc:"Context window size used in usage updates."))

let interrupt_grace =
  Arg.value
    (Arg.opt Arg.float
       (Option.value
          (Option.bind (Sys.getenv_opt "CLAUDE_INTERRUPT_GRACE") float_of_string_opt)
          ~default:5.0)
       (Arg.info [ "interrupt-grace" ] ~docv:"SECONDS"
          ~doc:
            "How long a cancelled turn may take to end after Claude is \
             interrupted, before Claude is killed instead (default: \
             $CLAUDE_INTERRUPT_GRACE or 5)."))

let no_restart =
  Arg.value
    (Arg.flag
       (Arg.info [ "no-restart" ]
          ~env:(Cmd.Env.info "CLAUDE_NO_RESTART")
          ~doc:
            "If Claude exits on its own, fail the turn and exit with its \
             status (0 becomes 1), instead of resuming it at the next prompt. \
             For agentd's relay mode, where the host must see the agent go. \
             A Claude killed by a cancel is still resumed: nothing failed."))

let term =
  Term.(
    const main $ claude_bin $ permission_mode $ model $ context_window
    $ interrupt_grace $ no_restart)

let () =
  enter_cgroup ();
  let cmd =
    Cmd.v
      (Cmd.info "claude-adapter" ~version:"0.1.0"
         ~doc:"ACP agent wrapping a long-lived Claude Code process.")
      term
  in
  exit (Cmd.eval cmd)
