(** One-off probe for the long-lived Claude stream-json contract.

    Sends two minimal user messages over one [claude -p --input-format
    stream-json] process and reports whether the process survives between
    turns. This executable is intentionally not part of [dune runtest]: it
    spends model quota. *)

let json_member key json = Yojson.Safe.Util.member key json

let string_member key json =
  match json_member key json with `String s -> Some s | _ -> None

let bool_member key json =
  match json_member key json with `Bool b -> Some b | _ -> None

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
              `List [ `Assoc [ ("type", `String "text"); ("text", `String text) ] ]
            );
          ] );
      ("parent_tool_use_id", `Null);
    ]

let send sink json =
  Eio.Flow.copy_string (Yojson.Safe.to_string json ^ "\n") sink

let summarize json =
  let typ = Option.value (string_member "type" json) ~default:"?" in
  let subtype = Option.value (string_member "subtype" json) ~default:"" in
  let session = Option.value (string_member "session_id" json) ~default:"" in
  let result =
    match string_member "result" json with
    | Some s -> Printf.sprintf " result=%S" s
    | None -> ""
  in
  Printf.printf "EVENT type=%s subtype=%s session=%s%s\n%!" typ subtype session
    result

let wait_for_result clock reader =
  let rec loop () =
    match Eio.Buf_read.line reader with
    | line ->
        let json =
          try Ok (Yojson.Safe.from_string line)
          with Yojson.Json_error message ->
            Error ("invalid JSON from claude: " ^ message)
        in
        (match json with
        | Error e -> Error e
        | Ok json ->
            summarize json;
            if string_member "type" json = Some "result" then Ok json
            else loop ())
    | exception End_of_file -> Error "claude exited before result"
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception exn -> Error (Printexc.to_string exn)
  in
  match
    Eio.Time.with_timeout clock 90.0 (fun () -> Ok (loop ()))
  with
  | Ok result -> result
  | Error `Timeout -> Error "timed out waiting for result"

let await_exit clock proc =
  match
    Eio.Time.with_timeout clock 5.0 (fun () -> Ok (Eio.Process.await proc))
  with
  | Ok status -> status
  | Error `Timeout ->
      Eio.Process.signal proc Sys.sigkill;
      Eio.Process.await proc

let main () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let mgr = Eio.Stdenv.process_mgr env in
  let bin = Option.value (Sys.getenv_opt "CLAUDE_BIN") ~default:"claude" in
  let session_id = Acp.uuid () in
  Printf.printf "PROBE session_id=%s bin=%s\n%!" session_id bin;
  let child_in, parent_out = Eio.Process.pipe ~sw mgr in
  let parent_in, child_out = Eio.Process.pipe ~sw mgr in
  let parent_err, child_err = Eio.Process.pipe ~sw mgr in
  let proc =
    Eio.Process.spawn ~sw mgr ~stdin:child_in ~stdout:child_out
      ~stderr:child_err
      [
        bin;
        "-p";
        "--input-format";
        "stream-json";
        "--output-format";
        "stream-json";
        "--verbose";
        "--session-id";
        session_id;
        "--permission-mode";
        "acceptEdits";
      ]
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let reader = Eio.Buf_read.of_flow ~max_size:(1024 * 1024) parent_err in
      let rec loop () =
        match Eio.Buf_read.line reader with
        | line ->
            if String.trim line <> "" then
              Printf.printf "STDERR %s\n%!" line;
            loop ()
        | exception End_of_file -> `Stop_daemon
      in
      loop ());
  let reader = Eio.Buf_read.of_flow ~max_size:(8 * 1024 * 1024) parent_in in
  send parent_out
    (user_message "Reply with exactly: ACP-TURN-1-OK and nothing else.");
  let first =
    match wait_for_result clock reader with
    | Ok result -> result
    | Error message -> failwith message
  in
  Printf.printf "TURN1_RESULT %s\n%!"
    (match string_member "result" first with Some s -> s | None -> "<none>");
  send parent_out
    (user_message "Reply with exactly: ACP-TURN-2-OK and nothing else.");
  let second =
    match wait_for_result clock reader with
    | Ok result -> result
    | Error message -> failwith message
  in
  Printf.printf "TURN2_RESULT %s\n%!"
    (match string_member "result" second with Some s -> s | None -> "<none>");
  let first_session = string_member "session_id" first in
  let second_session = string_member "session_id" second in
  Printf.printf "SESSION_STABLE %b\n%!"
    (first_session = second_session && first_session <> None);
  Eio.Flow.close parent_out;
  let status = await_exit clock proc in
  Printf.printf "PROCESS_EXIT %s\n%!"
    (match status with
    | `Exited code -> Printf.sprintf "exited:%d" code
    | `Signaled signal -> Printf.sprintf "signaled:%d" signal);
  Printf.printf "PROBE_OK\n%!"

let () =
  match main () with
  | () -> exit 0
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception exn ->
      Printf.eprintf "PROBE_FAILED %s\n%!" (Printexc.to_string exn);
      exit 1
