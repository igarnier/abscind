(* Acp_client against the real mock adapter (Acp_agent), over a pipe. *)

let mock_adapter =
  Filename.concat (Filename.dirname Sys.executable_name)
    "../apps/mock_adapter/mock_adapter.exe"

let with_client ?(initialize = true) f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let mgr = Eio.Stdenv.process_mgr env in
  let child_in, parent_out = Eio.Process.pipe ~sw mgr in
  let parent_in, child_out = Eio.Process.pipe ~sw mgr in
  let proc =
    Eio.Process.spawn ~sw mgr ~stdin:child_in ~stdout:child_out
      ~stderr:(Eio.Stdenv.stderr env) [ mock_adapter ]
  in
  (* Drop our copies of the child's ends, so that killing the adapter gives
     the client's read loop an end of file and the switch can finish. *)
  Eio.Flow.close child_in;
  Eio.Flow.close child_out;
  let client =
    Acp_client.create ~sw ~clock:(Eio.Stdenv.clock env)
      ~input:(Eio.Buf_read.of_flow ~max_size:(1024 * 1024) parent_in)
      ~write:(fun text -> Eio.Flow.copy_string text parent_out)
      ~handlers:(Acp_client.default_handlers ~on_update:ignore)
  in
  Fun.protect
    ~finally:(fun () -> Eio.Process.signal proc Sys.sigkill)
    (fun () ->
      if not initialize then f client
      else
        match
          Acp_client.initialize client
            ~client_info:(Acp.client_info ~name:"test" ~version:"0")
            ()
        with
        | Error failure ->
            Alcotest.fail (Jsonrpc.Peer.string_of_failure failure)
        | Ok _ -> f client)

let ok = function
  | Ok x -> x
  | Error failure -> Alcotest.fail (Jsonrpc.Peer.string_of_failure failure)

(* The error the other side answered with. *)
let remote_error = function
  | Error (Jsonrpc.Peer.Remote error) -> error
  | Error failure ->
      Alcotest.fail ("expected an error response, got: "
                     ^ Jsonrpc.Peer.string_of_failure failure)
  | Ok _ -> Alcotest.fail "expected an error response"

let code =
  Alcotest.testable
    (fun ppf code -> Format.pp_print_int ppf (Jsonrpc.Error.int_of_code code))
    ( = )

let error_code result = (remote_error result).code

let ids sessions = List.map (fun (s : Acp.session_info) -> s.session_id) sessions

let session_list () =
  with_client @@ fun client ->
  let advertised =
    match Acp_client.agent_capabilities client with
    | Some caps -> (
        match Acp.member "sessionCapabilities" caps with
        | Some sc -> Acp.member "list" sc <> None
        | None -> false)
    | None -> false
  in
  Alcotest.(check bool) "advertised" true advertised;
  let sessions, cursor = ok (Acp_client.list_sessions client ()) in
  Alcotest.(check (list string)) "empty before session/new" [] (ids sessions);
  Alcotest.(check (option string)) "no cursor" None cursor;
  let id = ok (Acp_client.new_session client ~cwd:"/work" ()) in
  let sessions, _ = ok (Acp_client.list_sessions client ()) in
  Alcotest.(check (list string)) "singleton" [ id ] (ids sessions);
  Alcotest.(check (list string)) "cwd" [ "/work" ]
    (List.map (fun (s : Acp.session_info) -> s.cwd) sessions);
  let matching, _ = ok (Acp_client.list_sessions client ~cwd:"/work" ()) in
  Alcotest.(check (list string)) "cwd filter, match" [ id ] (ids matching);
  let other, _ = ok (Acp_client.list_sessions client ~cwd:"/elsewhere" ()) in
  Alcotest.(check (list string)) "cwd filter, no match" [] (ids other);
  Alcotest.check code "cursor rejected" Invalid_params
    (error_code (Acp_client.list_sessions client ~cursor:"x" ()))

(* Session modes are not supported; config options are the agent's: one
   without any (this mock) answers Method_not_found, once the request is
   well-formed (the library checks its params first). *)
let unsupported_methods () =
  with_client @@ fun client ->
  let id = ok (Acp_client.new_session client ~cwd:"/work" ()) in
  let request method_ params = error_code (Jsonrpc.Peer.request (Acp_client.rpc client) method_ (Acp.obj params)) in
  Alcotest.check code "session/set_mode" Method_not_found (request "session/set_mode" [ ("sessionId", Acp.str id) ]);
  Alcotest.check code "session/set_config_option, no config options" Method_not_found
    (request "session/set_config_option"
       [ ("sessionId", Acp.str id); ("configId", Acp.str "model"); ("value", Acp.str "x") ]);
  Alcotest.check code "session/set_config_option, no configId" Invalid_params
    (request "session/set_config_option" [ ("sessionId", Acp.str id) ])

(* The agent answers with its own version, whatever the client asks for. *)
let agent_negotiates () =
  with_client @@ fun client ->
  List.iter
    (fun requested ->
      let params =
        Acp.obj
          [
            ("protocolVersion", Acp.int requested);
            ("clientInfo", Acp.client_info ~name:"test" ~version:"0");
          ]
      in
      let result =
        ok (Jsonrpc.Peer.request (Acp_client.rpc client) "initialize" params)
      in
      Alcotest.(check (option int))
        (Printf.sprintf "asked for %d" requested)
        (Some Acp.protocol_version)
        (Acp.int_member "protocolVersion" result))
    [ Acp.protocol_version; Acp.protocol_version + 1; 0 ]

(* The client gives up on an agent that answers with another version. The
   agent here is a bare JSON-RPC peer, in-process. *)
let client_rejects_other_version () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let to_agent_r, to_agent_w = Eio_unix.pipe sw in
  let to_client_r, to_client_w = Eio_unix.pipe sw in
  let agent =
    Jsonrpc.Peer.create ~sw ~clock ~name:"fake-agent" ()
      ~input:(Eio.Buf_read.of_flow ~max_size:65536 to_agent_r)
      ~write:(fun text -> Eio.Flow.copy_string text to_client_w)
  in
  Jsonrpc.Peer.set_request_handler agent (fun _ _ _ ->
      Ok (Acp.obj [ ("protocolVersion", Acp.int (Acp.protocol_version + 1)) ]));
  Jsonrpc.Peer.start agent;
  let client =
    Acp_client.create ~sw ~clock
      ~input:(Eio.Buf_read.of_flow ~max_size:65536 to_client_r)
      ~write:(fun text -> Eio.Flow.copy_string text to_agent_w)
      ~handlers:(Acp_client.default_handlers ~on_update:ignore)
  in
  let result =
    Acp_client.initialize client
      ~client_info:(Acp.client_info ~name:"test" ~version:"0")
      ()
  in
  Alcotest.(check bool) "initialize fails" true (Result.is_error result);
  Alcotest.(check bool) "connection closed" true
    (Jsonrpc.Peer.is_closed (Acp_client.rpc client));
  Alcotest.(check bool) "no capabilities kept" true
    (Acp_client.agent_capabilities client = None);
  (* Ends the read loops so the switch can finish. *)
  List.iter Eio.Flow.close [ to_agent_w; to_client_w ]

(* Session ids the agent chooses are checked before use (S5): a session/new
   answer with a path in it fails, and updates or permission requests for
   such an id never reach the handlers. The agent is a bare peer. *)
let session_ids_checked () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let to_agent_r, to_agent_w = Eio_unix.pipe sw in
  let to_client_r, to_client_w = Eio_unix.pipe sw in
  let agent =
    Jsonrpc.Peer.create ~sw ~clock ~name:"fake-agent" ()
      ~input:(Eio.Buf_read.of_flow ~max_size:65536 to_agent_r)
      ~write:(fun text -> Eio.Flow.copy_string text to_client_w)
  in
  let next_id = ref [ "../../v1/sandboxes"; ".."; String.make 129 'a'; ""; "6f1c2a90-1b2c-4d5e-8f90-0a1b2c3d4e5f" ] in
  Jsonrpc.Peer.set_request_handler agent (fun _ _ _ ->
      let update id = Acp.obj [ ("sessionId", Acp.str id); ("update", Acp.obj [ ("sessionUpdate", Acp.str "x") ]) ] in
      ignore (Jsonrpc.Peer.notify agent "session/update" (update "../x"));
      ignore (Jsonrpc.Peer.notify agent "session/update" (update "ok-1"));
      match !next_id with
      | id :: rest ->
          next_id := rest;
          Ok (Acp.obj [ ("sessionId", Acp.str id) ])
      | [] -> Ok (Acp.obj []));
  Jsonrpc.Peer.start agent;
  let updates = ref [] in
  let client =
    Acp_client.create ~sw ~clock
      ~input:(Eio.Buf_read.of_flow ~max_size:65536 to_client_r)
      ~write:(fun text -> Eio.Flow.copy_string text to_agent_w)
      ~handlers:(Acp_client.default_handlers ~on_update:(fun (u : Acp.session_update) -> updates := u.session_id :: !updates))
  in
  let session () = Acp_client.new_session client ~cwd:"/w" () in
  List.iter
    (fun what -> Alcotest.(check bool) what true (Result.is_error (session ())))
    [ "a path"; "dot dot"; "129 characters"; "empty" ];
  Alcotest.(check (result string reject)) "a UUID" (Ok "6f1c2a90-1b2c-4d5e-8f90-0a1b2c3d4e5f")
    (Result.map_error ignore (session ()));
  Alcotest.(check (list string)) "only valid ids reach on_update" [ "ok-1" ] (List.sort_uniq compare !updates);
  List.iter Eio.Flow.close [ to_agent_w; to_client_w ]

(* Agent side: bad params and unknown sessions get the spec's codes. *)
let agent_errors () =
  with_client @@ fun client ->
  let rpc = Acp_client.rpc client in
  Alcotest.check code "missing cwd" Invalid_params
    (error_code (Jsonrpc.Peer.request rpc "session/new" (Acp.obj [])));
  Alcotest.check code "bad prompt" Invalid_params
    (error_code
       (Jsonrpc.Peer.request rpc "session/prompt"
          (Acp.obj [ ("sessionId", Acp.str "x"); ("prompt", Acp.str "hi") ])));
  let unknown =
    remote_error
      (Acp_client.prompt client ~session_id:"nope" ~prompt:[ Acp.Text "hi" ])
  in
  Alcotest.(check (option bool)) "unknown session" (Some true)
    (Option.map (( = ) Acp.Error.Resource_not_found) (Acp.Error.code_of unknown));
  Alcotest.(check (option string)) "data.sessionId" (Some "nope")
    (Option.bind unknown.data (Acp.string_member "sessionId"));
  Alcotest.(check bool) "closing an unknown session succeeds" true
    (Result.is_ok (Acp_client.close_session client ~session_id:"nope"))

(* Nothing but initialize is served before initialize. *)
let before_initialize () =
  with_client ~initialize:false @@ fun client ->
  Alcotest.check code "session/new" Invalid_request
    (error_code (Acp_client.new_session client ~cwd:"/work" ()));
  Alcotest.check code "unknown method" Invalid_request
    (error_code
       (Jsonrpc.Peer.request (Acp_client.rpc client) "no/such/method"
          (Acp.obj [])));
  ok
    (Acp_client.initialize client
       ~client_info:(Acp.client_info ~name:"test" ~version:"0")
       ())
  |> ignore;
  Alcotest.(check bool) "session/new after initialize" true
    (Result.is_ok (Acp_client.new_session client ~cwd:"/work" ()))

(* Client side, against a bare in-process peer playing the agent: bad
   params, and capabilities the client does not implement. *)
let client_errors () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let to_agent_r, to_agent_w = Eio_unix.pipe sw in
  let to_client_r, to_client_w = Eio_unix.pipe sw in
  let agent =
    Jsonrpc.Peer.create ~sw ~clock ~name:"fake-agent" ()
      ~input:(Eio.Buf_read.of_flow ~max_size:65536 to_agent_r)
      ~write:(fun text -> Eio.Flow.copy_string text to_client_w)
  in
  Jsonrpc.Peer.start agent;
  let _client =
    Acp_client.create ~sw ~clock
      ~input:(Eio.Buf_read.of_flow ~max_size:65536 to_client_r)
      ~write:(fun text -> Eio.Flow.copy_string text to_agent_w)
      ~handlers:(Acp_client.default_handlers ~on_update:ignore)
  in
  let ask method_ params =
    error_code (Jsonrpc.Peer.request agent method_ (Acp.obj params))
  in
  Alcotest.check code "missing path" Invalid_params
    (ask "fs/read_text_file" [ ("sessionId", Acp.str "s") ]);
  Alcotest.check code "bad args" Invalid_params
    (ask "terminal/create"
       [ ("sessionId", Acp.str "s"); ("command", Acp.str "ls"); ("args", Acp.int 1) ]);
  Alcotest.check code "not implemented" Method_not_found
    (ask "fs/read_text_file" [ ("sessionId", Acp.str "s"); ("path", Acp.str "/x") ]);
  Alcotest.check code "unknown method" Method_not_found (ask "nope" []);
  List.iter Eio.Flow.close [ to_agent_w; to_client_w ]

(* Optional parameters: ill-typed or out of range, refused as invalid,
   never read as absent (C8). *)
let typed_params () =
  let serve m params =
    match Acp_client.serve (Acp_client.default_handlers ~on_update:ignore) m (`Assoc params) with
    | Ok _ -> None
    | Error (e : Jsonrpc.Error.t) -> Some (Jsonrpc.Error.int_of_code e.code)
  in
  let invalid = Some (Jsonrpc.Error.int_of_code Invalid_params) in
  let create extra = serve "terminal/create" (("command", `String "true") :: extra) in
  let read extra = serve "fs/read_text_file" (("path", `String "a") :: extra) in
  List.iter
    (fun (what, got) -> Alcotest.(check (option int)) what invalid got)
    [
      ("outputByteLimit negative", create [ ("outputByteLimit", `Int (-1)) ]);
      ("outputByteLimit a string", create [ ("outputByteLimit", `String "10") ]);
      ("outputByteLimit a float", create [ ("outputByteLimit", `Float 1.5) ]);
      ("cwd a number", create [ ("cwd", `Int 1) ]);
      ("line 0", read [ ("line", `Int 0) ]);
      ("limit negative", read [ ("limit", `Int (-1)) ]);
      ("limit a string", read [ ("limit", `String "1") ]);
    ];
  (* Well typed, or null: past validation, to the handler (which, by
     default, does not offer terminals or files). *)
  List.iter
    (fun (what, got) -> Alcotest.(check bool) what true (got <> invalid))
    [
      ("outputByteLimit 0", create [ ("outputByteLimit", `Int 0) ]);
      ("outputByteLimit null", create [ ("outputByteLimit", `Null) ]);
      ("line 1, limit 0", read [ ("line", `Int 1); ("limit", `Int 0) ]);
    ]

let () =
  Alcotest.run "acp-agent"
    [
      ( "initialize",
        [
          Alcotest.test_case "agent negotiates" `Quick agent_negotiates;
          Alcotest.test_case "client rejects other version" `Quick
            client_rejects_other_version;
        ] );
      ( "session",
        [
          Alcotest.test_case "session/list" `Quick session_list;
          Alcotest.test_case "unsupported methods" `Quick unsupported_methods;
        ] );
      ( "errors",
        [
          Alcotest.test_case "agent side" `Quick agent_errors;
          Alcotest.test_case "before initialize" `Quick before_initialize;
          Alcotest.test_case "client side" `Quick client_errors;
          Alcotest.test_case "typed optional params" `Quick typed_params;
          Alcotest.test_case "session ids checked" `Quick session_ids_checked;
        ] );
    ]
