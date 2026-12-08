(** A small, bidirectional JSON-RPC 2.0 peer over newline-delimited JSON.

    The same implementation is used on both sides of ACP: a peer can send
    requests, receive requests, send notifications, and receive notifications. *)

type id = Int of int | String of string | Null

module Error = struct
  type code =
    | Parse_error
    | Invalid_request
    | Method_not_found
    | Invalid_params
    | Internal_error
    | Other of int

  type t = { code : code; message : string; data : Yojson.Safe.t option }

  (* The only place where the standard codes appear as integers. *)
  let int_of_code = function
    | Parse_error -> -32700
    | Invalid_request -> -32600
    | Method_not_found -> -32601
    | Invalid_params -> -32602
    | Internal_error -> -32603
    | Other n -> n

  let code_of_int = function
    | -32700 -> Parse_error
    | -32600 -> Invalid_request
    | -32601 -> Method_not_found
    | -32602 -> Invalid_params
    | -32603 -> Internal_error
    | n -> Other n

  let make ?data code message = { code; message; data }
  let parse_error ?data message = make ?data Parse_error message
  let invalid_request ?data message = make ?data Invalid_request message

  (* The name echoed, bounded and escaped (900w69ht): it is the sender's
     own, but may be any length or bytes. *)
  let method_not_found method_ =
    make Method_not_found ("method not found: " ^ Log_text.shown method_)

  let invalid_params ?data message = make ?data Invalid_params message
  let internal_error ?data message = make ?data Internal_error message

  let to_string e = Printf.sprintf "%s (code %d)" e.message (int_of_code e.code)

  let to_json e =
    `Assoc
      ([ ("code", `Int (int_of_code e.code)); ("message", `String e.message) ]
      @ match e.data with Some data -> [ ("data", data) ] | None -> [])

  let of_json = function
    | `Assoc fields -> (
        let code =
          match List.assoc_opt "code" fields with
          | Some (`Int n) -> Some n
          | Some (`Intlit s) -> int_of_string_opt s
          | _ -> None
        in
        let message =
          match List.assoc_opt "message" fields with
          | Some (`String s) -> Some s
          | _ -> None
        in
        match (code, message) with
        | Some code, Some message ->
            Ok
              {
                code = code_of_int code;
                message;
                data = List.assoc_opt "data" fields;
              }
        | None, _ -> Error "error object missing integer code"
        | _, None -> Error "error object missing message")
    | _ -> Error "error must be an object"
end

exception Rpc_error of Error.t

type message =
  | Request of { id : id; method_ : string; params : Yojson.Safe.t }
  | Notification of { method_ : string; params : Yojson.Safe.t }
  | Response of { id : id; result : Yojson.Safe.t }
  | Error_response of { id : id; error : Error.t }

let src = Logs.Src.create "abscind_acp.jsonrpc"

module Log = (val Logs.src_log src)

let json_of_id = function
  | Int n -> `Int n
  | String s -> `String s
  | Null -> `Null

let id_of_json (json : Yojson.Safe.t) = match json with
  | `Int n -> Ok (Int n)
  | `Intlit s -> (
      match int_of_string_opt s with
      | Some n -> Ok (Int n)
      | None -> Error "invalid integer id")
  | `String s -> Ok (String s)
  | `Null -> Ok Null
  | _ -> Error "id must be an integer, a string or null"

let of_json = function
  | `Assoc fields -> (
      let get key : Yojson.Safe.t option = List.assoc_opt key fields in
      match get "jsonrpc" with
      | Some (`String "2.0") -> (
          match (get "id", get "method") with
          | Some id_json, Some (`String method_) -> (
              match id_of_json id_json with
              | Error e -> Error e
              | Ok id ->
                  let params =
                    Option.value (get "params") ~default:`Null
                  in
                  Ok (Request { id; method_; params }))
          | None, Some (`String method_) ->
              let params = Option.value (get "params") ~default:`Null in
              Ok (Notification { method_; params })
          | Some id_json, None -> (
              match id_of_json id_json with
              | Error e -> Error e
              | Ok id -> (
                  match (get "result", get "error") with
                  | Some result, None -> Ok (Response { id; result })
                  | None, Some error_json -> (
                      match Error.of_json error_json with
                      | Ok error -> Ok (Error_response { id; error })
                      | Error e -> Error e)
                  | _ ->
                      Error
                        "response must contain exactly one of result or error"))
          | None, None -> Error "message has neither id nor method"
          | Some _, Some _ -> Error "method must be a string"
          | None, Some _ -> Error "method must be a string")
      | Some _ -> Error "jsonrpc must be \"2.0\""
      | None -> Error "missing jsonrpc field")
  | _ -> Error "JSON-RPC message must be an object"

let to_json = function
  | Request { id; method_; params } ->
      let fields =
        [ ("jsonrpc", `String "2.0"); ("id", json_of_id id); ("method", `String method_) ]
        @ (match params with `Null -> [] | _ -> [ ("params", params) ])
      in
      `Assoc fields
  | Notification { method_; params } ->
      let fields =
        [ ("jsonrpc", `String "2.0"); ("method", `String method_) ]
        @ (match params with `Null -> [] | _ -> [ ("params", params) ])
      in
      `Assoc fields
  | Response { id; result } ->
      `Assoc
        [
          ("jsonrpc", `String "2.0");
          ("id", json_of_id id);
          ("result", result);
        ]
  | Error_response { id; error } ->
      `Assoc
        [
          ("jsonrpc", `String "2.0");
          ("id", json_of_id id);
          ("error", Error.to_json error);
        ]

let key_of_id = function
  | Int n -> "i:" ^ string_of_int n
  | String s -> "s:" ^ s
  | Null -> "null"

type failure =
  | Remote of Error.t
  | Closed
  | Timed_out
  | Write_failed
  | Bad_result of string

(* A remote error's message is the other side's text: bounded and escaped
   here, for every caller that logs or shows it (900w69ht). *)
let string_of_failure = function
  | Remote error -> Log_text.shown ~max:500 (Error.to_string error)
  | Closed -> "JSON-RPC connection closed"
  | Timed_out -> "request timed out"
  | Write_failed -> "write to the JSON-RPC connection failed"
  | Bad_result message -> "unusable result: " ^ Log_text.shown ~max:500 message

type request_handler =
  t -> string -> Yojson.Safe.t -> (Yojson.Safe.t, Error.t) result

and notification_handler = t -> string -> Yojson.Safe.t -> unit

(* A line accepted for writing. [Done]: written whole. [Failed]: its write
   failed or stalled. [Skipped]: its sender gave up before the writer began
   it, or the connection broke first; it is never sent. [Withdrawn]: its
   sender was cancelled while adding it, so it was never counted. *)
and item = {
  text : string;
  mutable state : [ `Queued | `Writing | `Done | `Failed | `Skipped | `Withdrawn ];
}

and t = {
  sw : Eio.Switch.t;
  input : Eio.Buf_read.t;
  write_raw : string -> unit;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  write_timeout : float;
  queue : item Eio.Stream.t;
      (** Lines for the writer, the only fiber that calls [write_raw]: a
          sender that is cancelled never leaves half a line. *)
  mutable accepted : int;  (** Items added and not yet done, written or not. *)
  mutable unanswered : int;  (** Requests from the other side whose answer is not accepted yet. *)
  drained : Eio.Condition.t;
      (** Broadcast when an item is done, when a request is answered, on a
          close and on a break. *)
  mutable broken : bool;  (** A write failed or made no progress: nothing more is written. *)
  pending : (string, (Yojson.Safe.t, failure) result -> unit) Hashtbl.t;
      (** How to end each request waiting for an answer: resolve its
          promise, after its [on_result] if it has one. *)
  mutable next_id : int;
  mutable request_handler : request_handler option;
  mutable notification_handler : notification_handler option;
  mutable started : bool;
  mutable closed : bool;
  closed_promise : unit Eio.Promise.t;
  closed_resolver : unit Eio.Promise.u;
  name : string;
}

let set_request_handler t handler = t.request_handler <- Some handler
let set_notification_handler t handler = t.notification_handler <- Some handler
let is_closed t = t.closed

let resolve_pending t id result =
  let key = key_of_id id in
  match Hashtbl.find_opt t.pending key with
  | None ->
      Log.debug (fun m ->
          m "%s: dropping response for unknown id %s" t.name (Log_text.shown key))
  | Some resolve ->
      Hashtbl.remove t.pending key;
      resolve result

(* Requests waiting for an answer fail with [failure]. *)
let close_with t failure =
  if not t.closed then (
    t.closed <- true;
    Hashtbl.iter (fun _ resolve -> resolve (Error failure)) t.pending;
    Hashtbl.clear t.pending;
    Eio.Promise.resolve t.closed_resolver ();
    Eio.Condition.broadcast t.drained)

let close t = close_with t Closed

(* --- Writing ------------------------------------------------------------ *)

exception Stalled

(* A line goes out in pieces of this size, each with its own deadline: a
   slow reader that takes a long line bit by bit is not taken for a stuck
   one. A pipe's writes up to this size are atomic, so a piece's write
   returns once the reader has made room for all of it. *)
let piece_size = 4096

let write_in_pieces ~clock ~timeout write text =
  let n = String.length text in
  let rec go off =
    if off < n then (
      let len = min piece_size (n - off) in
      let piece = if off = 0 && len = n then text else String.sub text off len in
      match
        Eio.Time.with_timeout clock timeout (fun () ->
            write piece;
            Ok ())
      with
      | Ok () -> go (off + len)
      | Error `Timeout -> raise Stalled)
  in
  go 0

module Line_writer = struct
  type t = {
    clock : float Eio.Time.clock_ty Eio.Resource.t;
    timeout : float;
    write_raw : string -> unit;
    lock : Eio.Mutex.t;
    mutable broken : bool;
  }

  exception Broken

  let create ~clock ?(timeout = 30.0) write_raw =
    { clock; timeout; write_raw; lock = Eio.Mutex.create (); broken = false }

  let is_broken t = t.broken

  (* [use_ro]: an exception releases the lock instead of poisoning it; no
     [Cancel.protect], so a cancelled caller stops waiting. A line that
     did not complete, for whatever reason, breaks the writer, since part
     of it may be out: the one place that sets [broken]. *)
  let write t line =
    Eio.Mutex.use_ro t.lock (fun () ->
        if t.broken then raise Broken;
        let completed = ref false in
        Fun.protect
          ~finally:(fun () -> if not !completed then t.broken <- true)
          (fun () ->
            write_in_pieces ~clock:t.clock ~timeout:t.timeout t.write_raw line;
            completed := true))
end

let write_line t text = write_in_pieces ~clock:t.clock ~timeout:t.write_timeout t.write_raw text

(* The connection can take no more: what is queued is dropped, and the
   requests waiting for an answer fail with [Write_failed]. *)
let break t reason =
  if not t.broken then (
    t.broken <- true;
    Log.warn (fun m -> m "%s: write failed: %s" t.name reason);
    close_with t Write_failed;
    Eio.Condition.broadcast t.drained)

let finish t item state =
  item.state <- state;
  t.accepted <- t.accepted - 1;
  Eio.Condition.broadcast t.drained

(* After a break it keeps taking lines, and drops them, so that a sender
   waiting for room in the queue returns. *)
let rec writer t : [ `Stop_daemon ] =
  let item = Eio.Stream.take t.queue in
  (match item.state with
  | `Withdrawn -> ()
  | `Queued when not t.broken -> (
      item.state <- `Writing;
      match write_line t item.text with
      | () -> finish t item `Done
      | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
      (* Broken before the item is done, so that [flush] cannot take it
         for written. *)
      | exception Stalled ->
          break t (Printf.sprintf "the other side took nothing for %gs" t.write_timeout);
          finish t item `Failed
      | exception exn ->
          break t (Printexc.to_string exn);
          finish t item `Failed)
  | _ -> finish t item `Skipped);
  writer t

let default_write_timeout = 30.0

let create ?(write_timeout = default_write_timeout) ~sw ~clock ~input ~write ~name () =
  let closed_promise, closed_resolver = Eio.Promise.create () in
  let t =
    {
      sw;
      input;
      write_raw = write;
      clock;
      write_timeout;
      queue = Eio.Stream.create 16;
      accepted = 0;
      unanswered = 0;
      drained = Eio.Condition.create ();
      broken = false;
      pending = Hashtbl.create 16;
      next_id = 1;
      request_handler = None;
      notification_handler = None;
      started = false;
      closed = false;
      closed_promise;
      closed_resolver;
      name;
    }
  in
  (* A daemon: the switch does not wait for it. A caller that must know its
     last lines went out calls [flush]. *)
  Eio.Fiber.fork_daemon ~sw (fun () -> writer t);
  t

(* Hands a line to the writer; waits while the queue is full. *)
let enqueue t text =
  if t.closed then Error (if t.broken then Write_failed else Closed)
  else
    let item = { text; state = `Queued } in
    (* Counted first: the writer may take it and be done with it before
       [add] returns. A cancelled [add] has not added it. *)
    t.accepted <- t.accepted + 1;
    match Eio.Stream.add t.queue item with
    | () ->
        (* A sender that waited for room may come back after a break: its
           line is lost unless it was written before. *)
        if t.broken && item.state <> `Done then Error Write_failed else Ok item
    | exception (Eio.Cancel.Cancelled _ as exn) ->
        item.state <- `Withdrawn;
        t.accepted <- t.accepted - 1;
        Eio.Condition.broadcast t.drained;
        raise exn

let line_of message = Yojson.Safe.to_string (to_json message) ^ "\n"
let send t message = Result.map ignore (enqueue t (line_of message))

let wait_written ?timeout t ready =
  let wait () =
    Eio.Condition.loop_no_mutex t.drained (fun () ->
        if t.broken then Some (Error Write_failed)
        else if t.accepted = 0 && ready () then Some (Ok ())
        else None)
  in
  match timeout with
  | None -> wait ()
  | Some seconds -> (
      match Eio.Time.with_timeout t.clock seconds (fun () -> Ok (wait ())) with
      | Ok result -> result
      | Error `Timeout -> Error Timed_out)

let flush ?timeout t = wait_written ?timeout t (fun () -> true)

(* On a closed peer, no answer can be sent any more. *)
let settle ?timeout t = wait_written ?timeout t (fun () -> t.closed || t.unanswered = 0)

let handle_request t id method_ params =
  Eio.Fiber.fork ~sw:t.sw (fun () ->
      t.unanswered <- t.unanswered + 1;
      Fun.protect ~finally:(fun () ->
          t.unanswered <- t.unanswered - 1;
          Eio.Condition.broadcast t.drained)
      @@ fun () ->
      let result =
        match t.request_handler with
        | None -> Error (Error.method_not_found method_)
        | Some handler -> (
            try handler t method_ params with
            | Rpc_error error -> Error error
            | Eio.Cancel.Cancelled _ as exn -> raise exn
            | exn ->
                Log.err (fun m ->
                    m "%s: handler for %s failed: %s" t.name (Log_text.shown method_)
                      (Log_text.shown ~max:1000 (Printexc.to_string exn)));
                Error (Error.internal_error "internal error"))
      in
      let response =
        match result with
        | Ok result -> Response { id; result }
        | Error error -> Error_response { id; error }
      in
      match send t response with
      | Ok () -> ()
      | Error failure ->
          Log.warn (fun m ->
              m "%s: could not answer %s: %s" t.name (Log_text.shown method_)
                (string_of_failure failure)))

let handle_notification t method_ params =
  Eio.Fiber.fork ~sw:t.sw (fun () ->
      match t.notification_handler with
      | None -> ()
      | Some handler -> (
          try handler t method_ params with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn ->
              Log.err (fun m ->
                  m "%s: notification handler for %s failed: %s" t.name
                    (Log_text.shown method_) (Log_text.shown ~max:1000 (Printexc.to_string exn)))))

(* Tell the other side its message was unusable. *)
let reply_error t id error =
  match send t (Error_response { id; error }) with
  | Ok () -> ()
  | Error failure ->
      Log.warn (fun m ->
          m "%s: could not report an invalid message: %s" t.name
            (string_of_failure failure))

(* A message [of_json] rejected, for [reason]. *)
let reject t json reason =
  Log.warn (fun m -> m "%s: invalid JSON-RPC message: %s" t.name (Log_text.shown reason));
  let fields = match json with `Assoc fields -> fields | _ -> [] in
  let id =
    match List.assoc_opt "id" fields with
    | Some json -> Result.value (id_of_json json) ~default:Null
    | None -> Null
  in
  let has key = List.mem_assoc key fields in
  if (not (has "method")) && (has "result" || has "error") then
    (* A malformed response. Answering it would read as an answer to one of
       the other side's own requests, so don't. If it names one of ours,
       fail that request instead of leaving it waiting. *)
    resolve_pending t id (Error (Bad_result reason))
  else reply_error t id (Error.invalid_request reason)

let dispatch_line t line =
  match Yojson.Safe.from_string line with
  | exception Yojson.Json_error message ->
      (* Yojson's message quotes the offending input. *)
      Log.warn (fun m -> m "%s: invalid JSON: %s" t.name (Log_text.shown message));
      reply_error t Null (Error.parse_error (Log_text.shown message))
  | `List _ ->
      Log.warn (fun m -> m "%s: dropping a batch" t.name);
      reply_error t Null (Error.invalid_request "batches are not supported")
  | json -> (
      match of_json json with
      | Error reason -> reject t json reason
      | Ok (Response { id; result }) -> resolve_pending t id (Ok result)
      | Ok (Error_response { id = Null; error }) ->
          (* The other side could not tell which message this is about,
             typically one it could not parse. *)
          Log.warn (fun m ->
              m "%s: error about an unidentified message: %s" t.name
                (Log_text.shown (Error.to_string error)))
      | Ok (Error_response { id; error }) ->
          resolve_pending t id (Error (Remote error))
      | Ok (Request { id; method_; params }) ->
          handle_request t id method_ params
      | Ok (Notification { method_; params }) ->
          handle_notification t method_ params)

(* However it ends, the peer is closed: nobody waits for an answer that
   cannot come. An exception from [dispatch_line] ends it too (C11): a line
   nested deeply enough overflows the stack in the parser, and what the
   other side sends must not fail [sw], which is the caller's. *)
let read_loop t =
  let rec loop () =
    match Eio.Buf_read.line t.input with
    | exception End_of_file -> ()
    | line ->
        let line = String.trim line in
        if line <> "" then dispatch_line t line;
        loop ()
  in
  Fun.protect
    ~finally:(fun () -> close t)
    (fun () ->
      try loop () with
      | Eio.Cancel.Cancelled _ as exn -> raise exn
      | exn ->
          Log.warn (fun m ->
              m "%s: read loop stopped: %s" t.name (Log_text.shown ~max:500 (Printexc.to_string exn))))

let start t =
  (* Two read loops would share out the lines between them. *)
  if t.started then invalid_arg "Jsonrpc.Peer.start: already started";
  t.started <- true;
  Eio.Fiber.fork ~sw:t.sw (fun () -> read_loop t)

let request ?timeout ?on_result t method_ params =
  if t.closed then Error (if t.broken then Write_failed else Closed)
  else
    let id = Int t.next_id in
    t.next_id <- t.next_id + 1;
    let key = key_of_id id in
    let promise, resolver = Eio.Promise.create () in
    (* [on_result] runs in the read loop, before the next message is
       dispatched: what it records is in place for that message. *)
    let resolve result =
      (match (result, on_result) with
      | Ok json, Some f -> (
          try f json with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn ->
              Log.err (fun m ->
                  m "%s: on_result for %s failed: %s" t.name method_ (Log_text.shown ~max:1000 (Printexc.to_string exn))))
      | _ -> ());
      try Eio.Promise.resolve resolver result with Invalid_argument _ -> ()
    in
    Hashtbl.replace t.pending key resolve;
    let queued = ref None in
    let run () =
      match enqueue t (line_of (Request { id; method_; params })) with
      | Error failure -> Error failure
      | Ok item ->
          queued := Some item;
          Eio.Promise.await promise
    in
    (* However the caller stops waiting (an answer, the timeout, a cancel,
       the peer closing), a line the writer has not begun is not sent:
       the other side must not act on a request nobody waits for. *)
    let give_up () =
      match !queued with
      | Some ({ state = `Queued; _ } as item) -> item.state <- `Skipped
      | _ -> ()
    in
    Fun.protect
      ~finally:(fun () ->
        Hashtbl.remove t.pending key;
        give_up ())
      (fun () ->
        match timeout with
        | None -> run ()
        | Some seconds -> (
            match Eio.Time.with_timeout t.clock seconds (fun () -> Ok (run ())) with
            | Ok result -> result
            | Error `Timeout -> Error Timed_out))

let notify t method_ params = send t (Notification { method_; params })
let await_closed t = Eio.Promise.await t.closed_promise

module Peer = struct
  type nonrec t = t

  type nonrec failure = failure =
    | Remote of Error.t
    | Closed
    | Timed_out
    | Write_failed
    | Bad_result of string

  let string_of_failure = string_of_failure
  let create = create
  let set_request_handler = set_request_handler
  let set_notification_handler = set_notification_handler
  let start = start
  let request = request
  let notify = notify
  let close = close
  let flush = flush
  let settle = settle
  let is_closed = is_closed
  let await_closed = await_closed
end
