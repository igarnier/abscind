(* WebSocket (RFC 6455), for the attach route: the server's handshake, and
   connections in either role. A client is here for tests and checks.

   Everything the RFC says an endpoint MUST check is checked; a peer that
   breaks a rule gets a close frame with the matching code (1002 protocol
   error, 1007 invalid UTF-8, 1009 too big) and the connection ends. No
   extension and no subprotocol is negotiated. *)

(* --- SHA-1 and base64, for the handshake --------------------------------- *)

let sha1 (s : string) =
  let ( +% ) = Int32.add in
  let rol x n = Int32.logor (Int32.shift_left x n) (Int32.shift_right_logical x (32 - n)) in
  let h = [| 0x67452301l; 0xEFCDAB89l; 0x98BADCFEl; 0x10325476l; 0xC3D2E1F0l |] in
  let ml = String.length s in
  let padded_len = (((ml + 8) / 64) + 1) * 64 in
  let msg = Bytes.make padded_len '\000' in
  Bytes.blit_string s 0 msg 0 ml;
  Bytes.set msg ml '\x80';
  Bytes.set_int64_be msg (padded_len - 8) (Int64.mul (Int64.of_int ml) 8L);
  let w = Array.make 80 0l in
  for chunk = 0 to (padded_len / 64) - 1 do
    for i = 0 to 15 do
      w.(i) <- Bytes.get_int32_be msg ((chunk * 64) + (i * 4))
    done;
    for i = 16 to 79 do
      w.(i) <-
        rol (Int32.logxor (Int32.logxor w.(i - 3) w.(i - 8)) (Int32.logxor w.(i - 14) w.(i - 16))) 1
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3) and e = ref h.(4) in
    for i = 0 to 79 do
      let f, k =
        if i < 20 then
          (Int32.logor (Int32.logand !b !c) (Int32.logand (Int32.lognot !b) !d), 0x5A827999l)
        else if i < 40 then (Int32.logxor !b (Int32.logxor !c !d), 0x6ED9EBA1l)
        else if i < 60 then
          ( Int32.logor (Int32.logor (Int32.logand !b !c) (Int32.logand !b !d)) (Int32.logand !c !d),
            0x8F1BBCDCl )
        else (Int32.logxor !b (Int32.logxor !c !d), 0xCA62C1D6l)
      in
      let temp = rol !a 5 +% f +% !e +% k +% w.(i) in
      e := !d;
      d := !c;
      c := rol !b 30;
      b := !a;
      a := temp
    done;
    h.(0) <- h.(0) +% !a;
    h.(1) <- h.(1) +% !b;
    h.(2) <- h.(2) +% !c;
    h.(3) <- h.(3) +% !d;
    h.(4) <- h.(4) +% !e
  done;
  let out = Bytes.create 20 in
  Array.iteri (fun i x -> Bytes.set_int32_be out (i * 4) x) h;
  Bytes.to_string out

let b64_alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let base64 s =
  let n = String.length s in
  let buf = Buffer.create (((n + 2) / 3) * 4) in
  let byte i = if i < n then Char.code s.[i] else 0 in
  let rec go i =
    if i < n then (
      let x = (byte i lsl 16) lor (byte (i + 1) lsl 8) lor byte (i + 2) in
      (* A group of 1, 2 or 3 bytes gives 2, 3 or 4 characters. *)
      let chars = min (n - i) 3 + 1 in
      for k = 0 to 3 do
        Buffer.add_char buf
          (if k < chars then b64_alphabet.[(x lsr (18 - (6 * k))) land 63] else '=')
      done;
      go (i + 3))
  in
  go 0;
  Buffer.contents buf

(* The length of the data a base64 string decodes to, if it is valid
   (canonical padding included). *)
let base64_decoded_length s =
  let n = String.length s in
  let valid c = String.contains b64_alphabet c in
  if n = 0 || n mod 4 <> 0 then None
  else
    let pad = if s.[n - 1] = '=' then if s.[n - 2] = '=' then 2 else 1 else 0 in
    if String.for_all valid (String.sub s 0 (n - pad)) then Some ((n / 4 * 3) - pad) else None

let guid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
let accept_key key = base64 (sha1 (key ^ guid))

(* --- The server's handshake ---------------------------------------------- *)

let header_has_token headers name token =
  List.exists
    (fun value ->
      List.exists
        (fun t -> String.lowercase_ascii (String.trim t) = token)
        (String.split_on_char ',' value))
    (Http.Header.get_multi headers name)

(* Whether a request asks for a WebSocket at all. *)
let is_upgrade request = header_has_token (Http.Request.headers request) "upgrade" "websocket"

(* The answer to an upgrade request: the 101 response, or a refusal (a
   status and a message) when the request is not a valid one. *)
let handshake request =
  let headers = Http.Request.headers request in
  let key = Option.map String.trim (Http.Header.get headers "sec-websocket-key") in
  if Http.Request.meth request <> `GET then Error (`Method_not_allowed, "WebSocket: GET only")
  else if Http.Request.version request <> `HTTP_1_1 then Error (`Bad_request, "WebSocket: HTTP/1.1 only")
  else if not (header_has_token headers "connection" "upgrade") then
    Error (`Bad_request, "WebSocket: Connection: Upgrade missing")
  else if Http.Header.get headers "sec-websocket-version" <> Some "13" then
    Error (`Upgrade_required, "WebSocket: version 13 only")
  else
    match key with
    | Some k when base64_decoded_length k = Some 16 ->
        Ok
          (Http.Response.make ~status:`Switching_protocols
             ~headers:
               (Http.Header.of_list
                  [
                    ("upgrade", "websocket");
                    ("connection", "Upgrade");
                    ("sec-websocket-accept", accept_key k);
                  ])
             ())
    | _ -> Error (`Bad_request, "WebSocket: invalid Sec-WebSocket-Key")

(* Headers for a refusal of version: the RFC asks to name the one we speak. *)
let refusal_headers = function
  | `Upgrade_required -> [ ("sec-websocket-version", "13") ]
  | _ -> []

(* After a WebSocket, the HTTP connection carries nothing else: a handler
   raises this at the end, so that the server drops the connection, and
   the server's [on_error] ignores it. *)
exception Connection_done

(* --- Connections ------------------------------------------------------------ *)

type role = Server | Client

type t = {
  role : role;
  r : Eio.Buf_read.t;
  w : Flush_deadline.t;  (** Every frame goes through it. *)
  deadline : (float Eio.Time.clock_ty Eio.Resource.t * float) option;
      (** The clock and the seconds a peer may take nothing of a frame
          being written ([Flush_deadline]); [None]: no deadline. *)
  max_message : int;
  mutable close_sent : bool;
  mutable closed : bool;
  mutable broken : bool;
      (** A write failed, stalled or was cancelled: nothing more is
          written (yayq552c). The one place that sets it is [write_frame]. *)
  rng : Random.State.t;  (** Masking keys (a client's). *)
}

type message = Text of string | Binary of string

(* Why a connection ended: a close frame's code and reason, which side
   closed, or the transport's end. *)
type ended =
  | Closed_by_peer of int option * string
  | Closed_by_us of int * string  (** The peer broke a rule. *)
  | Transport_ended

(* [clock]: frames are written with a progress deadline of [write_timeout]
   seconds (control's side); without it, none (test clients). *)
let create ?(max_message = 16 * 1024 * 1024) ?clock ?(write_timeout = 30.0) role r w =
  {
    role;
    r;
    w = Flush_deadline.create w;
    deadline = Option.map (fun c -> (c, write_timeout)) clock;
    max_message;
    close_sent = false;
    closed = false;
    broken = false;
    rng = Random.State.make_self_init ();
  }

exception Closed

(* The peer took nothing of a frame for the deadline's seconds. *)
exception Write_stalled = Flush_deadline.Stalled

let write_frame t ~opcode payload =
  if t.broken then raise Closed;
  let len = String.length payload in
  let header = Buffer.create 14 in
  Buffer.add_char header (Char.chr (0x80 lor opcode));
  let mask_bit = match t.role with Client -> 0x80 | Server -> 0 in
  if len < 126 then Buffer.add_char header (Char.chr (mask_bit lor len))
  else if len < 65536 then (
    Buffer.add_char header (Char.chr (mask_bit lor 126));
    Buffer.add_uint16_be header len)
  else (
    Buffer.add_char header (Char.chr (mask_bit lor 127));
    Buffer.add_int64_be header (Int64.of_int len));
  let payload =
    match t.role with
    | Server -> payload
    | Client ->
        let mask = String.init 4 (fun _ -> Char.chr (Random.State.int t.rng 256)) in
        Buffer.add_string header mask;
        String.mapi (fun i c -> Char.chr (Char.code c lxor Char.code mask.[i land 3])) payload
  in
  let header = Buffer.contents header in
  (* No lock and nothing protected (yayq552c): the two
     [Flush_deadline.string] calls (each a [Buf_write.string]) put the frame in the buffer whole, since they never yield
     (flush_deadline.ml says where in Eio), so frames from several fibers
     cannot interleave. Only the flush waits, cancellably and under the
     deadline. Whatever fails here (the writer closed, a stall, a
     cancellation) breaks the connection: the frame may be half sent, so
     no frame may follow it. *)
  try
    Flush_deadline.string t.w header;
    Flush_deadline.string t.w payload;
    match t.deadline with
    | None -> Flush_deadline.flush_unbounded t.w
    | Some (clock, idle) -> Flush_deadline.flush ~clock ~idle t.w
  with exn ->
    t.broken <- true;
    raise exn

let check_open t = if t.close_sent || t.closed || t.broken then raise Closed

let send_text t text =
  check_open t;
  write_frame t ~opcode:0x1 text

let send_binary t data =
  check_open t;
  write_frame t ~opcode:0x2 data

(* Sends a close frame once; errors are ignored, the peer may be gone. *)
let send_close t code reason =
  if not (t.close_sent || t.broken) then (
    t.close_sent <- true;
    let payload = Bytes.create 2 in
    Bytes.set_uint16_be payload 0 code;
    try write_frame t ~opcode:0x8 (Bytes.to_string payload ^ reason) with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | _ -> ())

let close ?(code = 1000) ?(reason = "") t = send_close t code reason

(* Close codes a peer may send (RFC 6455 7.4, and the IANA registry). *)
let valid_close_code c =
  (c >= 1000 && c <= 1003) || (c >= 1007 && c <= 1014) || (c >= 3000 && c <= 4999)

exception Violation of int * string

let violation code reason = raise (Violation (code, reason))

(* Incremental UTF-8 validation, so that invalid text is refused as soon
   as its bytes arrive (RFC 6455 8.1: fail fast), whatever the
   fragmentation. [need]: continuation bytes still expected; [lo] and [hi]:
   the bounds of the next one, which exclude overlong forms, surrogates
   and code points above U+10FFFF. *)
type utf8 = { mutable need : int; mutable lo : int; mutable hi : int }

let utf8_start () = { need = 0; lo = 0x80; hi = 0xBF }

let utf8_feed v c =
  if v.need = 0 then (
    let start need lo hi =
      v.need <- need;
      v.lo <- lo;
      v.hi <- hi;
      true
    in
    match c with
    | c when c < 0x80 -> true
    | c when c >= 0xC2 && c <= 0xDF -> start 1 0x80 0xBF
    | 0xE0 -> start 2 0xA0 0xBF
    | 0xED -> start 2 0x80 0x9F
    | c when c >= 0xE1 && c <= 0xEF -> start 2 0x80 0xBF
    | 0xF0 -> start 3 0x90 0xBF
    | c when c >= 0xF1 && c <= 0xF3 -> start 3 0x80 0xBF
    | 0xF4 -> start 3 0x80 0x8F
    | _ -> false)
  else if c >= v.lo && c <= v.hi then (
    v.need <- v.need - 1;
    v.lo <- 0x80;
    v.hi <- 0xBF;
    true)
  else false

let utf8_complete v = v.need = 0

(* One frame: fin, opcode, payload (unmasked), and the UTF-8 validator of
   the text message it belongs to, from [text opcode] (fed as the payload
   arrives, in whatever pieces it does). *)
let read_frame t ~room ~text =
  let b0 = Char.code (Eio.Buf_read.any_char t.r) in
  let b1 = Char.code (Eio.Buf_read.any_char t.r) in
  let fin = b0 land 0x80 <> 0 and opcode = b0 land 0x0f in
  if b0 land 0x70 <> 0 then violation 1002 "reserved bits set";
  let masked = b1 land 0x80 <> 0 in
  (match (t.role, masked) with
  | Server, false -> violation 1002 "unmasked frame from a client"
  | Client, true -> violation 1002 "masked frame from a server"
  | _ -> ());
  let len =
    match b1 land 0x7f with
    | 126 ->
        let l = String.get_uint16_be (Eio.Buf_read.take 2 t.r) 0 in
        if l < 126 then violation 1002 "length not minimally encoded";
        l
    | 127 ->
        let l = String.get_int64_be (Eio.Buf_read.take 8 t.r) 0 in
        if Int64.compare l 0L < 0 then violation 1002 "length with the high bit set";
        if Int64.compare l 65536L < 0 then violation 1002 "length not minimally encoded";
        if Int64.compare l (Int64.of_int room) > 0 then violation 1009 "message too big";
        Int64.to_int l
    | n -> n
  in
  let control = opcode land 0x8 <> 0 in
  if control && len > 125 then violation 1002 "control frame too long";
  if control && not fin then violation 1002 "fragmented control frame";
  if (not control) && len > room then violation 1009 "message too big";
  let mask = if masked then Eio.Buf_read.take 4 t.r else "" in
  let utf8 = text opcode in
  let payload = Bytes.create len in
  let rec fill pos =
    if pos < len then (
      Eio.Buf_read.ensure t.r 1;
      let n = min (Eio.Buf_read.buffered_bytes t.r) (len - pos) in
      let chunk = Eio.Buf_read.take n t.r in
      for i = 0 to n - 1 do
        let c = Char.code chunk.[i] in
        let c = if masked then c lxor Char.code mask.[(pos + i) land 3] else c in
        Bytes.unsafe_set payload (pos + i) (Char.unsafe_chr c);
        match utf8 with
        | Some v when not (utf8_feed v c) -> violation 1007 "text not UTF-8"
        | _ -> ()
      done;
      fill (pos + n))
  in
  fill 0;
  (fin, opcode, Bytes.unsafe_to_string payload, utf8)

(* The next message, answering pings and the close handshake on the way;
   [Error] once the connection has ended. *)
let receive t =
  let rec next ~partial =
    let room =
      t.max_message - match partial with Some (_, b, _) -> Buffer.length b | None -> 0
    in
    (* Text is checked as it comes: a new text message gets a validator,
       its continuations use it. *)
    let text opcode =
      match (opcode, partial) with
      | 0x1, None -> Some (utf8_start ())
      | 0x0, Some (_, _, v) -> v
      | _ -> None
    in
    let fin, opcode, payload, utf8 = read_frame t ~room ~text in
    match (opcode, partial) with
    | 0x9, _ ->
        (if not (t.close_sent || t.broken) then
           try write_frame t ~opcode:0xA payload with
           | Eio.Cancel.Cancelled _ as exn -> raise exn
           | _ -> ());
        next ~partial
    | 0xA, _ -> next ~partial
    | 0x8, _ ->
        let code, reason =
          match String.length payload with
          | 0 -> (None, "")
          | 1 -> violation 1002 "close frame of one byte"
          | _ ->
              let code = String.get_uint16_be payload 0 in
              let reason = String.sub payload 2 (String.length payload - 2) in
              if not (valid_close_code code) then violation 1002 "invalid close code";
              if not (String.is_valid_utf_8 reason) then violation 1007 "close reason not UTF-8";
              (Some code, reason)
        in
        (* Answer with the same code, as the RFC suggests. *)
        send_close t (Option.value code ~default:1000) "";
        Error (Closed_by_peer (code, reason))
    | (0x1 | 0x2), None ->
        if fin then complete opcode payload utf8
        else (
          let b = Buffer.create (String.length payload * 2) in
          Buffer.add_string b payload;
          next ~partial:(Some (opcode, b, utf8)))
    | 0x0, Some (first, b, _) ->
        Buffer.add_string b payload;
        if fin then complete first (Buffer.contents b) utf8 else next ~partial
    | 0x0, None -> violation 1002 "continuation without a message"
    | (0x1 | 0x2), Some _ -> violation 1002 "new message inside a fragmented one"
    | _ -> violation 1002 "unknown opcode"
  and complete opcode payload utf8 =
    match (opcode, utf8) with
    | 0x1, Some v ->
        if utf8_complete v then Ok (Text payload) else violation 1007 "text not UTF-8"
    | 0x1, None -> assert false
    | _ -> Ok (Binary payload)
  in
  if t.closed then Error Transport_ended
  else
    try next ~partial:None with
    | Violation (code, reason) ->
        send_close t code reason;
        t.closed <- true;
        Error (Closed_by_us (code, reason))
    | End_of_file | Eio.Io _ | Eio.Buf_read.Buffer_limit_exceeded ->
        t.closed <- true;
        Error Transport_ended

(* --- A client, for tests and checks ------------------------------------- *)

module Client = struct
  (* Opens a WebSocket over [flow] (already connected) to [resource]. The
     refusal of an upgrade comes back as its status line and body. *)
  let connect ~sw flow ~host ~resource ~headers =
    let rng = Random.State.make_self_init () in
    let key = base64 (String.init 16 (fun _ -> Char.chr (Random.State.int rng 256))) in
    let r = Eio.Buf_read.of_flow ~max_size:(64 * 1024 * 1024) flow in
    let w_ready, set_w = Eio.Promise.create () in
    Eio.Fiber.fork_daemon ~sw (fun () ->
        Eio.Buf_write.with_flow flow (fun w ->
            Eio.Promise.resolve set_w w;
            Eio.Fiber.await_cancel ()));
    let w = Eio.Promise.await w_ready in
    Eio.Buf_write.string w
      (Printf.sprintf
         "GET %s HTTP/1.1\r\n\
          Host: %s\r\n\
          Upgrade: websocket\r\n\
          Connection: Upgrade\r\n\
          Sec-WebSocket-Key: %s\r\n\
          Sec-WebSocket-Version: 13\r\n\
          %s\r\n"
         resource host key
         (String.concat "" (List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") headers)));
    Eio.Buf_write.flush w;
    let status = Eio.Buf_read.line r in
    let rec read_headers acc =
      match Eio.Buf_read.line r with
      | "" -> acc
      | l -> (
          match String.index_opt l ':' with
          | Some i ->
              read_headers
                ( ( String.lowercase_ascii (String.sub l 0 i),
                    String.trim (String.sub l (i + 1) (String.length l - i - 1)) )
                :: acc )
          | None -> read_headers acc)
    in
    let hs = read_headers [] in
    if
      String.length status >= 12
      && String.sub status 9 3 = "101"
      && List.assoc_opt "sec-websocket-accept" hs = Some (accept_key key)
    then Ok (create Client r w)
    else
      let body =
        match List.assoc_opt "content-length" hs with
        | Some n -> ( try Eio.Buf_read.take (int_of_string n) r with Eio.Cancel.Cancelled _ as e -> raise e | _ -> "")
        | None -> ""
      in
      Error (status, body)
end
