(** Deterministic ACP agent used for development and tests.

    It exercises the parts of the protocol that the real Claude adapter will
    not use in phase 1: ACP permission requests, client-side file access, and
    terminal execution. *)

type session = {
  id : string;
  cwd : string;
  mutable cancelled : bool;
  mutable busy : bool;
  mcp_servers : Yojson.Safe.t list;  (** As given in session/new. *)
}

let uuid = Acp.uuid

let sessions : (string, session) Hashtbl.t = Hashtbl.create 8

let get_session session_id =
  match Hashtbl.find_opt sessions session_id with
  | Some session -> Ok session
  | None -> Error (Acp.Error.session_not_found ~session_id)

let send agent session update =
  Acp_agent.send_update agent ~session_id:session.id ~update

(* For the stdio MCP servers of a session (set in [main]). *)
let use_mcp : (Yojson.Safe.t -> string) ref = ref (fun _ -> "no MCP support")

let sleep clock seconds =
  Eio.Time.sleep clock seconds

let prompt_text prompt =
  prompt
  |> List.filter_map (function Acp.Text text -> Some text | _ -> None)
  |> String.concat "\n"

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec loop i =
    i + ln <= lh
    && (String.sub haystack i ln = needle || loop (i + 1))
  in
  ln = 0 || loop 0

let ask_permission agent session tool_call =
  Acp_agent.request_permission agent ~session_id:session.id ~tool_call
    ~options:
      [
        (* Listed first, so that clients must not just take the first
           "allow" option. *)
        { Acp.option_id = "always"; name = "Always allow"; kind = "allow_always" };
        { Acp.option_id = "allow"; name = "Allow once"; kind = "allow_once" };
        { Acp.option_id = "deny"; name = "Reject"; kind = "reject_once" };
      ]

let read_readme agent session =
  let path = Filename.concat session.cwd "README.md" in
  let params =
    Acp.read_text_file_params ~session_id:session.id ~path ()
  in
  let rpc = Acp_agent.rpc agent in
  match Jsonrpc.Peer.request rpc "fs/read_text_file" params ~timeout:5.0 with
  | Ok result -> (
      match Acp.string_member "content" result with
      | Some content ->
          send agent session
            (Acp.agent_message_chunk
               ~text:(Printf.sprintf "README.md says:\n%s" content))
      | None -> ())
  | Error error ->
      send agent session
        (Acp.agent_message_chunk
           ~text:(Printf.sprintf "Could not read README.md: %s" (Jsonrpc.Peer.string_of_failure error)))

let run_terminal ?(label = "Terminal output") ?(script = "echo hello from terminal") agent session =
  let rpc = Acp_agent.rpc agent in
  let params =
    Acp.terminal_create_params ~session_id:session.id ~command:"sh"
      ~args:[ "-c"; script ] ()
  in
  match Jsonrpc.Peer.request rpc "terminal/create" params ~timeout:5.0 with
  | Error error ->
      send agent session
        (Acp.agent_message_chunk
           ~text:(Printf.sprintf "terminal/create failed: %s" (Jsonrpc.Peer.string_of_failure error)))
  | Ok result -> (
      match Acp.string_member "terminalId" result with
      | None -> ()
      | Some terminal_id -> (
          let wait_params =
            Acp.terminal_id_params ~session_id:session.id ~terminal_id
          in
          (match
             Jsonrpc.Peer.request rpc "terminal/wait_for_exit" wait_params
               ~timeout:10.0
           with
          | Error error ->
              send agent session
                (Acp.agent_message_chunk
                   ~text:
                     (Printf.sprintf "terminal/wait_for_exit failed: %s"
                        (Jsonrpc.Peer.string_of_failure error)))
          | Ok _ -> ());
          match
            Jsonrpc.Peer.request rpc "terminal/output" wait_params ~timeout:5.0
          with
          | Error error ->
              send agent session
                (Acp.agent_message_chunk
                   ~text:
                     (Printf.sprintf "terminal/output failed: %s"
                        (Jsonrpc.Peer.string_of_failure error)))
          | Ok output -> (
              match Acp.string_member "output" output with
              | Some text ->
                  send agent session
                    (Acp.agent_message_chunk
                       ~text:(Printf.sprintf "%s:\n%s" label text))
              | None -> ())))

(* A terminal that would run for 5 minutes, killed: its exit, as
   terminal/wait_for_exit gives it. For checking that agentd's kills work
   where the terminal runs as another user (gsjee8gp). *)
let kill_terminal agent session =
  let rpc = Acp_agent.rpc agent in
  let say text = send agent session (Acp.agent_message_chunk ~text) in
  let failed what error = say (Printf.sprintf "%s failed: %s" what (Jsonrpc.Peer.string_of_failure error)) in
  let params = Acp.terminal_create_params ~session_id:session.id ~command:"sleep" ~args:[ "300" ] () in
  match Jsonrpc.Peer.request rpc "terminal/create" params ~timeout:5.0 with
  | Error error -> failed "terminal/create" error
  | Ok result -> (
      match Acp.string_member "terminalId" result with
      | None -> ()
      | Some terminal_id -> (
          let id_params = Acp.terminal_id_params ~session_id:session.id ~terminal_id in
          match Jsonrpc.Peer.request rpc "terminal/kill" id_params ~timeout:5.0 with
          | Error error -> failed "terminal/kill" error
          | Ok _ -> (
              match Jsonrpc.Peer.request rpc "terminal/wait_for_exit" id_params ~timeout:10.0 with
              | Error error -> failed "terminal/wait_for_exit" error
              | Ok status ->
                  let signal = Option.value ~default:"none" (Acp.string_member "signal" status) in
                  say (Printf.sprintf "Killed terminal: signal %s" signal))))

let run_prompt agent clock session prompt =
  if session.busy then Error (Jsonrpc.Error.internal_error "session busy")
  else begin
    session.busy <- true;
    session.cancelled <- false;
    Fun.protect
      ~finally:(fun () -> session.busy <- false)
      (fun () ->
        let text = prompt_text prompt in
        send agent session
          (Acp.agent_message_chunk
             ~text:"I'll inspect the workspace and run the checks.");
        sleep clock 0.05;
        let lower = String.lowercase_ascii text in
        if contains lower "read" then read_readme agent session;
        if contains lower "terminal" then run_terminal agent session;
        if contains lower "kill" then kill_terminal agent session;
        (* A terminal that says who it runs as, and leaves a sleeper that
           left its process group and session: for checking that terminals
           run as the agent, in their adapter's cgroup, and that what they
           leave goes with it (ynjf6zhy). *)
        if contains lower "escape" then
          run_terminal ~label:"Escape terminal" agent session
            ~script:"echo \"uid $(id -u) gid $(id -g) groups $(id -G)\"; setsid sleep 300 < /dev/null > /dev/null 2>&1 & echo \"sleeper $!\"";
        (* Each stdio MCP server: the handshake, its tools, a call to the
           first one, as an MCP client of today does. *)
        if contains lower "mcp" then
          List.iter
            (fun server -> send agent session (Acp.agent_message_chunk ~text:(!use_mcp server)))
            session.mcp_servers;
        if contains lower "slow" then (
          for i = 1 to 5 do
            if not session.cancelled then (
              sleep clock 0.15;
              send agent session
                (Acp.agent_message_chunk
                   ~text:(Printf.sprintf "working... %d/5" i))
            )
          done
        );
        let tool_call =
          `Assoc
            [
              ("toolCallId", `String ("tool-" ^ uuid ()));
              ("title", `String "Run the test suite");
              ("kind", `String "execute");
              ("status", `String "pending");
              ("rawInput", `Assoc [ ("command", `String "npm test") ]);
            ]
        in
        let tool_call_id =
          Option.value (Acp.string_member "toolCallId" tool_call) ~default:"tool"
        in
        send agent session
          (`Assoc
            [
              ("sessionUpdate", `String "tool_call");
              ("toolCallId", `String tool_call_id);
              ("title", `String "Run the test suite");
              ("kind", `String "execute");
              ("status", `String "pending");
              ("rawInput", `Assoc [ ("command", `String "npm test") ]);
            ]);
        if session.cancelled then Ok Acp.Cancelled
        else
          match ask_permission agent session tool_call with
          (* Cancelled while it waited: ACP has the turn end so, whatever the
             answer. *)
          | _ when session.cancelled -> Ok Acp.Cancelled
          | Some ("allow" | "always") ->
              send agent session
                (Acp.tool_call_update ~tool_call_id ~status:"completed"
                   ~content:[ Acp.tool_call_content "exit 0" ] ());
              send agent session
                (Acp.agent_message_chunk ~text:"Tests passed. Done.");
              Ok Acp.End_turn
          | _ ->
              send agent session
                (Acp.tool_call_update ~tool_call_id ~status:"failed"
                   ~content:[ Acp.tool_call_content "permission denied" ] ());
              send agent session
                (Acp.agent_message_chunk ~text:"Skipped the test run.");
              Ok Acp.End_turn)
  end

let main () =
  Logs.set_reporter (Log_text.reporter ());
  Logs.set_level (Some Logs.Info);
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let input =
    Eio.Buf_read.of_flow ~max_size:(8 * 1024 * 1024) (Eio.Stdenv.stdin env)
  in
  let write text = Eio.Flow.copy_string text (Eio.Stdenv.stdout env) in
  let mgr = Eio.Stdenv.process_mgr env in
  (use_mcp :=
     fun server ->
       let member = Acp.member in
       let str k j = match member k j with Some (`String s) -> s | _ -> "" in
       match member "command" server with
       | Some (`String command) -> (
           let args =
             match member "args" server with
             | Some (`List l) -> List.filter_map (function `String a -> Some a | _ -> None) l
             | _ -> []
           in
           try
             Eio.Switch.run @@ fun msw ->
             let child_in, to_server = Eio.Process.pipe ~sw:msw mgr in
             let from_server, child_out = Eio.Process.pipe ~sw:msw mgr in
             let proc = Eio.Process.spawn ~sw:msw mgr ~stdin:child_in ~stdout:child_out (command :: args) in
             Eio.Flow.close child_in;
             Eio.Flow.close child_out;
             let r = Eio.Buf_read.of_flow ~max_size:(1 lsl 24) from_server in
             let send j = Eio.Flow.copy_string (Yojson.Safe.to_string j ^ "\n") to_server in
             let call id meth params =
               send (`Assoc [ ("jsonrpc", `String "2.0"); ("id", `Int id); ("method", `String meth); ("params", params) ]);
               Eio.Time.with_timeout_exn clock 10.0 (fun () -> Yojson.Safe.from_string (Eio.Buf_read.line r))
             in
             let init =
               call 1 "initialize"
                 (`Assoc
                   [
                     ("protocolVersion", `String "2025-06-18");
                     ("capabilities", `Assoc []);
                     ("clientInfo", `Assoc [ ("name", `String "mock-adapter"); ("version", `String "0.1.0") ]);
                   ])
             in
             send (`Assoc [ ("jsonrpc", `String "2.0"); ("method", `String "notifications/initialized") ]);
             let server_name =
               match member "result" init with Some r -> str "name" (Option.value (member "serverInfo" r) ~default:`Null) | None -> "?"
             in
             let tools =
               match Option.bind (member "result" (call 2 "tools/list" (`Assoc []))) (member "tools") with
               | Some (`List l) -> List.map (str "name") l
               | _ -> []
             in
             let called =
               match tools with
               | first :: _ -> (
                   let res = call 3 "tools/call" (`Assoc [ ("name", `String first); ("arguments", `Assoc [ ("text", `String "hi") ]) ]) in
                   match Option.bind (member "result" res) (member "content") with
                   | Some (`List (c :: _)) -> str "text" c
                   | _ -> "error: " ^ Yojson.Safe.to_string res)
               | [] -> "no tool"
             in
             Eio.Flow.close to_server;
             ignore (Eio.Process.await proc);
             Printf.sprintf "MCP %s (%s): tools %s; %s" (str "name" server) server_name (String.concat "," tools) called
           with Eio.Cancel.Cancelled _ as e -> raise e | e -> Printf.sprintf "MCP %s failed: %s" (str "name" server) (Printexc.to_string e))
       | _ -> Printf.sprintf "MCP %s: not a stdio server" (str "name" server));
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
          (* MOCK_SESSION_ID, for tests: every session gets that id. *)
          let id =
            match Sys.getenv_opt "MOCK_SESSION_ID" with Some id when id <> "" -> id | _ -> uuid ()
          in
          Hashtbl.replace sessions id
            { id; cwd; cancelled = false; busy = false; mcp_servers };
          Ok id);
      on_prompt =
        (fun ~session_id ~prompt ->
          Result.bind (get_session session_id) (fun session ->
              run_prompt (current_agent ()) clock session prompt));
      on_cancel =
        (fun ~session_id ->
          match Hashtbl.find_opt sessions session_id with
          | Some session -> session.cancelled <- true
          | None -> ());
      (* The mock keeps nothing across processes: it advertises neither. *)
      on_load_session = (fun ~session_id:_ ~cwd:_ ~mcp_servers:_ -> Error (Jsonrpc.Error.method_not_found "session/load"));
      on_resume_session = (fun ~session_id:_ ~cwd:_ ~mcp_servers:_ -> Error (Jsonrpc.Error.method_not_found "session/resume"));
      on_close =
        (fun ~session_id -> Hashtbl.remove sessions session_id);
      on_delete = (fun ~session_id -> Hashtbl.remove sessions session_id);
      on_list =
        (fun () ->
          Hashtbl.fold
            (fun _ (session : session) acc ->
              { Acp.session_id = session.id; cwd = session.cwd; title = None;
                updated_at = None }
              :: acc)
            sessions []);
      on_config_options = Acp_agent.no_config_options;
      on_set_config_option = Acp_agent.config_options_unsupported;
    }
  in
  let agent =
    Acp_agent.create ~sw ~clock ~input ~write
      ~agent_info:
        (Acp.obj
           [ ("name", `String "mock-adapter"); ("version", `String "0.1.0") ])
      ~capabilities:
        (Acp.agent_capabilities ~session_close:true ~session_list:true ())
      ~handlers
  in
  agent_ref := Some agent;
  (* Exit when agentd goes away, rather than linger as an orphan. *)
  Acp_agent.await_closed agent;
  ignore (Acp_agent.flush ~timeout:2.0 agent);
  exit 0

let () = main ()
