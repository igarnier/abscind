let src = Logs.Src.create "egress" ~doc:"The sandboxes' egress proxy"

module Log = (val Logs.src_log src : Logs.LOG)

(* Text a client chose (a request's method or target), for the log: at
   most 200 bytes, then "...", and escaped (String.escaped: every byte that
   is not printable ASCII as \ddd), so that it cannot carry control
   characters or escape sequences into the terminal of whoever reads the
   log, nor make a line as long as a request head. *)
let shown s =
  let s = if String.length s > 200 then String.sub s 0 200 ^ "..." else s in
  String.escaped s

(* {1 Policy} *)

type host_pattern = Exact of string | Subdomains_of of string
type pattern = { host : host_pattern; port : int }
type sandbox = {
  name : string;
  token : string;
  allow : pattern list;
  terminate : string list;
  credential : (string * string) option;
}
type policy = { sandboxes : sandbox list; deny_addresses : Eio.Net.Ipaddr.v4v6 list }

(* A DNS name, lowercased, without a final dot: labels of letters, digits
   and hyphens (underscores too, seen in the wild), at least one dot, and a
   last label that is neither all digits nor hexadecimal ("0x7f.1"): no
   real TLD is, and getaddrinfo would read such names as IPv4 addresses. *)
let normalize_name s =
  let s = String.lowercase_ascii s in
  let s =
    if String.length s > 0 && s.[String.length s - 1] = '.' then String.sub s 0 (String.length s - 1)
    else s
  in
  let label_ok l =
    l <> "" && String.length l <= 63
    && String.for_all (function 'a' .. 'z' | '0' .. '9' | '-' | '_' -> true | _ -> false) l
    && l.[0] <> '-'
    && l.[String.length l - 1] <> '-'
  in
  let labels = String.split_on_char '.' s in
  if String.length s > 253 || List.length labels < 2 || not (List.for_all label_ok labels) then None
  else
    let last = List.nth labels (List.length labels - 1) in
    if String.for_all (function '0' .. '9' -> true | _ -> false) last || String.starts_with ~prefix:"0x" last then None
    else Some s

let split_port s =
  match String.rindex_opt s ':' with
  | None -> Ok (s, None)
  | Some i -> (
      let p = String.sub s (i + 1) (String.length s - i - 1) in
      match int_of_string_opt p with
      | Some n when n >= 1 && n <= 65535 && String.for_all (function '0' .. '9' -> true | _ -> false) p ->
          Ok (String.sub s 0 i, Some n)
      | _ -> Error ("bad port in " ^ s))

let pattern_of_string s =
  match split_port s with
  | Error e -> Error e
  | Ok (h, port) -> (
      let port = Option.value port ~default:443 in
      let wild, h =
        if String.starts_with ~prefix:"*." h then (true, String.sub h 2 (String.length h - 2))
        else (false, h)
      in
      match normalize_name h with
      | None -> Error ("not a host name: " ^ s)
      | Some h -> Ok { host = (if wild then Subdomains_of h else Exact h); port })

let pattern_to_string { host; port } =
  let h = match host with Exact h -> h | Subdomains_of d -> "*." ^ d in
  if port = 443 then h else Printf.sprintf "%s:%d" h port

let matches { host; port } h p =
  p = port
  &&
  match host with
  | Exact e -> e = h
  | Subdomains_of d -> String.ends_with ~suffix:("." ^ d) h

let policy_of_json json =
  let ( let* ) = Result.bind in
  let all f l =
    List.fold_right
      (fun x acc ->
        let* acc = acc in
        let* y = f x in
        Ok (y :: acc))
      l (Ok [])
  in
  let sandbox = function
    | `Assoc fields -> (
        match (List.assoc_opt "name" fields, List.assoc_opt "token" fields, List.assoc_opt "allow" fields) with
        | Some (`String name), Some (`String token), Some (`List allow) when name <> "" && token <> "" ->
            let* allow =
              all (function `String s -> pattern_of_string s | _ -> Error "allow: strings only") allow
            in
            let* terminate =
              match List.assoc_opt "terminate" fields with
              | None -> Ok []
              | Some (`List l) ->
                  all
                    (function
                      | `String s -> (
                          match normalize_name s with Some h -> Ok h | None -> Error ("terminate: not a host name: " ^ s))
                      | _ -> Error "terminate: strings only")
                    l
              | Some _ -> Error "terminate: a list"
            in
            (* Never quoted in an error: it is a secret. *)
            let* credential =
              match List.assoc_opt "credential" fields with
              | None -> Ok None
              | Some (`Assoc c) -> (
                  match (List.assoc_opt "header" c, List.assoc_opt "value" c) with
                  | Some (`String h), Some (`String v)
                    when h <> ""
                         && String.for_all (function 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false) h
                         && v <> ""
                         && not (String.exists (fun c -> Char.code c < 0x20 || Char.code c = 0x7f) v) ->
                      Ok (Some (h, v))
                  | _ -> Error "credential: a lowercase header name and a value without control characters")
              | Some _ -> Error "credential: an object"
            in
            Ok { name; token; allow; terminate; credential }
        | _ -> Error "a sandbox needs a name, a token and an allow list")
    | _ -> Error "a sandbox is an object"
  in
  let address = function
    | `String a -> (
        match Unix.inet_addr_of_string a with
        | ip -> Ok (Eio_unix.Net.Ipaddr.of_unix ip)
        | exception Failure _ -> Error ("not an IP address: " ^ a))
    | _ -> Error "denyAddresses: strings only"
  in
  match json with
  | `Assoc fields -> (
      match (List.assoc_opt "sandboxes" fields, List.assoc_opt "denyAddresses" fields) with
      | Some (`List l), deny ->
          let* sandboxes = all sandbox l in
          let names = List.map (fun s -> s.name) sandboxes in
          let* () =
            if List.length (List.sort_uniq compare names) = List.length names then Ok ()
            else Error "two sandboxes have the same name"
          in
          let* deny_addresses =
            match deny with
            | None -> Ok []
            | Some (`List l) -> all address l
            | Some _ -> Error "denyAddresses: a list"
          in
          Ok { sandboxes; deny_addresses }
      | _ -> Error "no sandboxes list")
  | _ -> Error "the policy is an object"

let policy_to_json policy =
  `Assoc
    [
      ( "denyAddresses",
        `List
          (List.map
             (fun ip -> `String (Format.asprintf "%a" Eio.Net.Ipaddr.pp ip))
             policy.deny_addresses) );
      ( "sandboxes",
        `List
          (List.map
             (fun s ->
               `Assoc
                 ([
                    ("name", `String s.name);
                    ("token", `String s.token);
                    ("allow", `List (List.map (fun p -> `String (pattern_to_string p)) s.allow));
                    ("terminate", `List (List.map (fun h -> `String h) s.terminate));
                  ]
                 @
                 match s.credential with
                 | None -> []
                 | Some (h, v) -> [ ("credential", `Assoc [ ("header", `String h); ("value", `String v) ]) ]))
             policy.sandboxes) );
    ]

type refusal =
  | Unauthenticated
  | Bad_target of string
  | Not_allowed of string * string * int

(* Compares all of both strings whatever they hold: the time taken depends
   on the lengths only. *)
let equal_constant_time a b =
  let la = String.length a and lb = String.length b in
  let d = ref (la lxor lb) in
  for i = 0 to max la lb - 1 do
    let ca = if i < la then Char.code a.[i] else 0 in
    let cb = if i < lb then Char.code b.[i] else 0 in
    d := !d lor (ca lxor cb)
  done;
  !d = 0

let credentials authorization =
  match authorization with
  | None -> None
  | Some v -> (
      match String.index_opt (String.trim v) ' ' with
      | None -> None
      | Some i ->
          let v = String.trim v in
          let scheme = String.lowercase_ascii (String.sub v 0 i) in
          let b64 = String.trim (String.sub v (i + 1) (String.length v - i - 1)) in
          if scheme <> "basic" then None
          else
            match Base64.decode b64 with
            | Error _ -> None
            | Ok s -> (
                match String.index_opt s ':' with
                | None -> None
                | Some j -> Some (String.sub s 0 j, String.sub s (j + 1) (String.length s - j - 1))))

let decide policy ~authorization ~target =
  match credentials authorization with
  | None -> Error Unauthenticated
  | Some (name, token) -> (
      match List.find_opt (fun s -> s.name = name) policy.sandboxes with
      | Some s when equal_constant_time s.token token -> (
          match split_port target with
          | Ok (h, Some port) -> (
              match normalize_name h with
              | None -> Error (Bad_target target)
              | Some h ->
                  if List.exists (fun p -> matches p h port) s.allow then Ok (s.name, h, port)
                  else Error (Not_allowed (s.name, h, port)))
          | _ -> Error (Bad_target target))
      | _ -> Error Unauthenticated)

(* Public IPv4 addresses: not "this network", private, shared (CGNAT),
   loopback, link-local, IETF protocol assignments, the TEST-NETs,
   benchmarking, multicast or reserved. *)
let v4_ok a b c =
  not
    (a = 0 || a = 10 || a = 127
    || (a = 100 && b land 0xc0 = 64)
    || (a = 169 && b = 254)
    || (a = 172 && b land 0xf0 = 16)
    || (a = 192 && b = 0 && (c = 0 || c = 2))
    || (a = 192 && b = 168)
    || (a = 198 && b land 0xfe = 18)
    || (a = 198 && b = 51 && c = 100)
    || (a = 203 && b = 0 && c = 113)
    || a >= 224)

(* An IPv4 address an IPv6 one stands for (mapped, compatible, NAT64 or
   6to4), as 4 bytes, so that it is judged and compared as IPv4. *)
let embedded_v4 o =
  let byte i = Char.code o.[i] in
  let zeros a n = List.for_all (fun i -> byte i = 0) (List.init n (fun i -> a + i)) in
  if String.length o <> 16 then None
  else if zeros 0 10 && byte 10 = 0xff && byte 11 = 0xff then Some (String.sub o 12 4)
  else if zeros 0 12 && not (zeros 12 3) then Some (String.sub o 12 4) (* ::a.b.c.d, not :: or ::1 *)
  else if byte 0 = 0 && byte 1 = 0x64 && byte 2 = 0xff && byte 3 = 0x9b && zeros 4 8 then Some (String.sub o 12 4)
  else if byte 0 = 0x20 && byte 1 = 0x02 then Some (String.sub o 2 4)
  else None

let canonical (ip : Eio.Net.Ipaddr.v4v6) =
  match embedded_v4 (ip :> string) with Some v4 -> v4 | None -> (ip :> string)

let default_address_ok (ip : Eio.Net.Ipaddr.v4v6) =
  let o = canonical ip in
  let byte i = Char.code o.[i] in
  match String.length o with
  | 4 -> v4_ok (byte 0) (byte 1) (byte 2)
  | 16 ->
      let b0 = byte 0 and b1 = byte 1 in
      not
        (List.for_all (fun i -> byte i = 0) (List.init 15 Fun.id) (* :: and ::1 *)
        || b0 = 0xff (* multicast *)
        || (b0 = 0xfe && b1 land 0x80 = 0x80) (* link-local and site-local *)
        || b0 land 0xfe = 0xfc (* unique local *)
        || (b0 = 0x20 && b1 = 0x01 && byte 2 = 0x0d && byte 3 = 0xb8) (* documentation *))
  | _ -> false

let denied policy ip = List.exists (fun d -> canonical d = canonical ip) policy.deny_addresses

(* {1 TLS termination} *)

type ca = X509.Certificate.t * X509.Private_key.t

type termination = {
  ca : unit -> (ca, string) result;
  upstream : X509.Authenticator.t;
  leaf_key : X509.Private_key.t;  (** One key for every certificate the proxy issues. *)
  leaves : (string, string * X509.Certificate.t) Hashtbl.t;
      (** Per host: the CA certificate it was issued under (its PEM) and the
          certificate. *)
}

let rng = lazy (Mirage_crypto_rng_unix.use_default ())

let termination ~ca ~upstream =
  Lazy.force rng;
  { ca; upstream; leaf_key = X509.Private_key.generate `P256; leaves = Hashtbl.create 4 }

let read_file path = try Ok (In_channel.with_open_bin path In_channel.input_all) with Sys_error e -> Error e

let ca_of_files ~cert ~key =
  let cache = ref None in
  fun () ->
    let ( let* ) = Result.bind in
    let* cert_pem = read_file cert in
    let* key_pem = read_file key in
    match !cache with
    | Some (c, k, v) when c = cert_pem && k = key_pem -> Ok v
    | _ ->
        let msg r = Result.map_error (fun (`Msg m) -> m) r in
        let* c = msg (X509.Certificate.decode_pem cert_pem) in
        let* k = msg (X509.Private_key.decode_pem key_pem) in
        cache := Some (cert_pem, key_pem, (c, k));
        Ok (c, k)

let ptime t = Option.get (Ptime.of_float_s t)

(* The certificate the proxy answers for [host] with: issued by the CA,
   for that name only, a week at most and never past the CA. Kept until
   the CA changes. *)
let leaf t (ca_cert, ca_key) host =
  let ca_pem = X509.Certificate.encode_pem ca_cert in
  match Hashtbl.find_opt t.leaves host with
  | Some (pem, cert) when pem = ca_pem
    && Ptime.is_later (snd (X509.Certificate.validity cert)) ~than:(ptime (Unix.gettimeofday () +. 86400.)) ->
      Ok cert
  | _ -> (
      let name = [ X509.Distinguished_name.(Relative_distinguished_name.singleton (CN (Common_name.v host))) ] in
      let now = Unix.gettimeofday () in
      let until = min (now +. (7. *. 86400.)) (Ptime.to_float_s (snd (X509.Certificate.validity ca_cert))) in
      let extensions =
        X509.Extension.(
          empty
          |> add Subject_alt_name (false, X509.General_name.(singleton DNS [ host ]))
          |> add Basic_constraints (true, (false, None))
          |> add Key_usage (true, [ `Digital_signature ])
          |> add Ext_key_usage (false, [ `Server_auth ])
          |> add Authority_key_id
               (false, (Some (X509.Public_key.id (X509.Certificate.public_key ca_cert)), X509.General_name.empty, None)))
      in
      match X509.Signing_request.create name t.leaf_key with
      | Error (`Msg e) -> Error e
      | Ok req -> (
          match
            X509.Signing_request.sign req ~valid_from:(ptime (now -. 3600.)) ~valid_until:(ptime until) ~extensions
              ca_key (X509.Certificate.subject ca_cert)
          with
          | Error e -> Error (Fmt.to_to_string X509.Validation.pp_signature_error e)
          | Ok cert ->
              Hashtbl.replace t.leaves host (ca_pem, cert);
              Ok cert))

(* {1 Serving} *)

let max_head = 16 * 1024

let respond flow status reason extra =
  let head =
    Printf.sprintf "HTTP/1.1 %d %s\r\n%sContent-Length: 0\r\nConnection: close\r\n\r\n" status reason
      (String.concat "" (List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") extra))
  in
  try Eio.Flow.copy_string head flow with Eio.Io _ -> ()

(* The request line and headers, up to the empty line. *)
let read_head buf =
  let line () =
    let l = Eio.Buf_read.line buf in
    if String.ends_with ~suffix:"\r" l then String.sub l 0 (String.length l - 1) else l
  in
  match String.split_on_char ' ' (line ()) with
  | [ meth; target; version ] when String.starts_with ~prefix:"HTTP/1." version ->
      let rec headers acc =
        match line () with
        | "" -> List.rev acc
        | l -> (
            match String.index_opt l ':' with
            | Some i ->
                let k = String.lowercase_ascii (String.trim (String.sub l 0 i)) in
                let v = String.trim (String.sub l (i + 1) (String.length l - i - 1)) in
                headers ((k, v) :: acc)
            | None -> headers acc)
      in
      Some (meth, target, headers [])
  | _ -> None

(* [`Connected], [`Forbidden] (every address the name has is refused) or
   [`Failed] (none answered, or there are none). *)
let connect ~sw ~net ~clock ~address_ok ~resolve ~policy host port =
  let all = resolve host port in
  let addrs =
    List.filter_map
      (function `Tcp (ip, p) when address_ok ip && not (denied policy ip) -> Some (`Tcp (ip, p)) | _ -> None)
      all
  in
  let rec try_ = function
    | [] -> `Failed
    | addr :: rest -> (
        match Eio.Time.with_timeout_exn clock 10.0 (fun () -> Eio.Net.connect ~sw net addr) with
        | conn -> `Connected conn
        | exception (Eio.Io _ | Eio.Time.Timeout) -> try_ rest)
  in
  if all <> [] && addrs = [] then `Forbidden else try_ addrs

(* {2 Time bounds}

   Every wait on a peer is bounded, so that a connection that is stuck
   ends and gives back its slot: the request head and each address's
   connect (10 s), both TLS handshakes ([handshake_timeout], 30 s, the
   whole handshake, however slowly its bytes come), each read and each
   piece of a write ([idle], 600 s). A write's deadline is on progress, one
   piece at a time, so a slow reader is not cut off. Progress as the kernel
   reports it: a blocked write is woken once about a third of the socket's
   send buffer is free, so a reader must take that much (a few MB at most)
   within [idle]; at 600 s, anything faster than a few KB/s.

   What this does not buy: a peer that takes one piece (64 KiB) just inside
   each [idle], or sends a byte as often, holds its connection for as long
   as it likes, on purpose. Such a sandbox holds its own slots
   ([max_per_peer], 64 of [max_connections], 1024), which harms itself;
   this ends what is stuck, not what is held. *)

let piece_size = 65536

(* [write ~clock ~idle dst s]: [s] in pieces, each within [idle] seconds,
   or Eio.Time.Timeout. What a timeout leaves on the wire is part of a
   message: the connection must then end, which the callers' top level
   does (one place per connection decides it). *)
let write ~clock ~idle dst s =
  let len = String.length s in
  let rec go off =
    if off < len then (
      let n = min piece_size (len - off) in
      Eio.Time.with_timeout_exn clock idle (fun () -> Eio.Flow.write dst [ Cstruct.of_string ~off ~len:n s ]);
      go (off + n))
  in
  go 0

(* A shutdown of a TLS flow writes its close_notify: to a peer that reads
   nothing, that could wait for ever. 10 s, as the head and the connect. *)
let shutdown_send ~clock flow =
  try Eio.Time.with_timeout_exn clock 10.0 (fun () -> Eio.Flow.shutdown flow `Send)
  with Eio.Io _ | Eio.Time.Timeout | Tls_eio.Tls_alert _ | Tls_eio.Tls_failure _ -> ()

(* Both directions until each ends, or until neither has carried anything
   for [idle] seconds: then the tunnel is closed. [client_src] is what the
   client sends ([client] itself, or a buffer over it). *)
let relay ~clock ~idle ~client_src client upstream =
  let last = ref (Eio.Time.now clock) in
  let one_way src dst =
    let b = Cstruct.create 65536 in
    let rec loop () =
      match Eio.Flow.single_read src b with
      | n ->
          last := Eio.Time.now clock;
          (* A peer that stops reading while the other direction still
             carries bytes (which keeps the watchdog quiet) is caught
             here. *)
          Eio.Time.with_timeout_exn clock idle (fun () -> Eio.Flow.write dst [ Cstruct.sub b 0 n ]);
          loop ()
      | exception End_of_file -> ()
    in
    loop ();
    try Eio.Flow.shutdown dst `Send with Eio.Io _ -> ()
  in
  let rec watchdog () =
    let left = !last +. idle -. Eio.Time.now clock in
    if left > 0. then (
      Eio.Time.sleep clock left;
      watchdog ())
  in
  try
    Eio.Fiber.first
      (fun () ->
        Eio.Fiber.both
          (fun () -> one_way client_src upstream)
          (fun () -> one_way upstream client))
      watchdog
  with Eio.Io _ | Tls_eio.Tls_alert _ | Tls_eio.Tls_failure _ | Eio.Time.Timeout -> ()

(* {2 HTTP/1.1 over a terminated connection} *)

exception Bad_message of int * string
(** Status for the client, and why (for the log; never a header's value). *)

(* Each wait on the network, bounded (the idle timeout). *)
type reader = { read : 'a. (unit -> 'a) -> 'a }

let max_head_bytes = 64 * 1024
let max_headers = 200

(* RFC 9110: a field name is a token; a value is visible characters,
   obs-text, spaces and tabs: never CR, LF or NUL, which could make the
   next hop see a header we did not (a credential of the sandbox's own). *)
let token_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9'
  | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_' | '`' | '|' | '~' ->
      true
  | _ -> false

let value_char c = c = ' ' || c = '\t' || (c >= '!' && c <> '\127')
let start_char c = c = ' ' || (c >= '!' && c <> '\127')

(* A request or response head: the start line and the headers, in order,
   names as sent. Within [max_head_bytes] and [max_headers]; obs-fold, a
   name that is not a token, or a control character refused (400). *)
let read_message_head (r : reader) buf =
  let total = ref 0 in
  let line () =
    let l = r.read (fun () -> Eio.Buf_read.line buf) in
    total := !total + String.length l + 2;
    if !total > max_head_bytes then raise (Bad_message (431, "head too large"));
    if String.ends_with ~suffix:"\r" l then String.sub l 0 (String.length l - 1) else l
  in
  let start = line () in
  if not (String.for_all start_char start) then raise (Bad_message (400, "a control character in the start line"));
  let rec headers n acc =
    match line () with
    | "" -> List.rev acc
    | _ when n >= max_headers -> raise (Bad_message (431, "too many headers"))
    | l when l.[0] = ' ' || l.[0] = '\t' -> raise (Bad_message (400, "a folded header line"))
    | l -> (
        match String.index_opt l ':' with
        | Some i when i > 0 && String.for_all token_char (String.sub l 0 i) ->
            let value = String.sub l (i + 1) (String.length l - i - 1) in
            if not (String.for_all value_char value) then raise (Bad_message (400, "a bad character in a header value"));
            headers (n + 1) ((String.sub l 0 i, String.trim value) :: acc)
        | _ -> raise (Bad_message (400, "a malformed header line")))
  in
  (start, headers 0 [])

let header name headers =
  List.filter_map (fun (k, v) -> if String.lowercase_ascii k = name then Some v else None) headers

let has_token name token headers =
  List.exists
    (fun v ->
      List.exists (fun t -> String.lowercase_ascii (String.trim t) = token) (String.split_on_char ',' v))
    (header name headers)

type framing = Length of int | Chunked | Until_close | Empty

(* How a message's body is delimited (RFC 9112, 6.3). A request has no
   body without Content-Length or Transfer-Encoding; a response may run
   until the connection closes. *)
let framing ~request headers =
  match (header "transfer-encoding" headers, header "content-length" headers) with
  | _ :: _, _ :: _ -> raise (Bad_message (400, "both Transfer-Encoding and Content-Length"))
  | [ te ], [] ->
      if String.lowercase_ascii (String.trim te) = "chunked" then Chunked
      else raise (Bad_message (501, "a transfer coding other than chunked"))
  | _ :: _ :: _, [] -> raise (Bad_message (501, "several Transfer-Encoding headers"))
  | [], lengths -> (
      match List.sort_uniq compare (List.map String.trim lengths) with
      | [] -> if request then Empty else Until_close
      | [ n ] when n <> "" && String.length n <= 18 && String.for_all (function '0' .. '9' -> true | _ -> false) n ->
          Length (int_of_string n)
      | _ -> raise (Bad_message (400, "a bad Content-Length")))

let write_head (out : string -> unit) start headers =
  let b = Buffer.create 1024 in
  Buffer.add_string b start;
  Buffer.add_string b "\r\n";
  List.iter
    (fun (k, v) ->
      Buffer.add_string b k;
      Buffer.add_string b ": ";
      Buffer.add_string b v;
      Buffer.add_string b "\r\n")
    headers;
  Buffer.add_string b "\r\n";
  out (Buffer.contents b)

(* What is there, up to [n] bytes, as soon as there is something: a
   stream is passed on as it comes. *)
let take_available (r : reader) buf n =
  r.read (fun () -> Eio.Buf_read.ensure buf 1);
  Eio.Buf_read.take (min n (Eio.Buf_read.buffered_bytes buf)) buf

let copy_body ?(keep_trailers = true) (r : reader) src (out : string -> unit) = function
  | Empty -> ()
  | Length n ->
      let rec go n =
        if n > 0 then (
          let s = take_available r src n in
          out s;
          go (n - String.length s))
      in
      go n
  | Until_close ->
      let rec go () =
        match take_available r src 65536 with
        | s ->
            out s;
            go ()
        | exception End_of_file -> ()
      in
      go ()
  | Chunked ->
      let line () =
        let l = r.read (fun () -> Eio.Buf_read.line src) in
        if String.ends_with ~suffix:"\r" l then String.sub l 0 (String.length l - 1) else l
      in
      let rec chunks () =
        let size_line = line () in
        let hex = String.trim (match String.index_opt size_line ';' with Some i -> String.sub size_line 0 i | None -> size_line) in
        let size =
          if hex <> "" && String.length hex <= 15
             && String.for_all (function '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false) hex
          then int_of_string ("0x" ^ hex)
          else raise (Bad_message (400, "a bad chunk size"))
        in
        if size = 0 then (
          (* Trailers, then the end. *)
          let rec trailers acc =
            match line () with "" -> List.rev acc | t -> trailers (t :: acc)
          in
          let t = trailers [] in
          let t = if keep_trailers then t else [] in
          out (String.concat "" ("0\r\n" :: List.map (fun t -> t ^ "\r\n") t) ^ "\r\n"))
        else (
          out (Printf.sprintf "%x\r\n" size);
          let rec data n =
            if n > 0 then (
              let s = take_available r src n in
              out s;
              data (n - String.length s))
          in
          data size;
          if line () <> "" then raise (Bad_message (400, "a chunk without its CRLF"));
          out "\r\n";
          chunks ())
      in
      chunks ()

(* The path of a request target, for the log: never its query. *)
let path_of target = match String.index_opt target '?' with Some i -> String.sub target 0 i | None -> target

(* Requests from the client, one after the other, to the host: the
   sandbox's credential headers dropped and [credential] set; the answers
   back as they come. Until either side closes, a message is malformed,
   or nothing comes for [idle] seconds, or a piece of a write is not taken
   within them. The connection to the host lives as long as the client's:
   nothing is kept or reused after either ends. *)
let forward ~clock ~idle ~credential ~host ~log ~on_answer down up =
  let r = { read = (fun f -> Eio.Time.with_timeout_exn clock idle f) } in
  let to_down = write ~clock ~idle down and to_up = write ~clock ~idle up in
  let cbuf = Eio.Buf_read.of_flow down ~max_size:(1024 * 1024) in
  let ubuf = Eio.Buf_read.of_flow up ~max_size:(1024 * 1024) in
  let refuse status why =
    log (Printf.sprintf "refuse: %s" why);
    let reason =
      match status with
      | 417 -> "Expectation Failed"
      | 431 -> "Request Header Fields Too Large"
      | 501 -> "Not Implemented"
      | 505 -> "HTTP Version Not Supported"
      | _ -> "Bad Request"
    in
    try to_down (Printf.sprintf "HTTP/1.1 %d %s\r\nContent-Length: 0\r\nConnection: close\r\n\r\n" status reason)
    with Eio.Io _ | Tls_eio.Tls_alert _ | Tls_eio.Tls_failure _ -> ()
  in
  let dropped = [ "authorization"; "x-api-key"; "proxy-authorization" ] @ match credential with Some (h, _) -> [ h ] | None -> [] in
  let rec loop () =
    match read_message_head r cbuf with
    | exception End_of_file -> ()
    | exception Eio.Buf_read.Buffer_limit_exceeded -> refuse 431 "head too large"
    | exception Bad_message (status, why) -> refuse status why
    | start, headers -> (
        match String.split_on_char ' ' start with
        | [ meth; target; "HTTP/1.1" ]
          when meth <> "" && String.for_all token_char meth && target <> "" && meth <> "CONNECT" -> (
            let expect = List.map (fun v -> String.lowercase_ascii (String.trim v)) (header "expect" headers) in
            (* The request goes to the host the client connected to, and only
               there: an absolute or authority target, or another Host, could
               have the host's front end route it, with control's credential,
               elsewhere (S1). *)
            let host_ok v =
              let v = String.lowercase_ascii (String.trim v) in
              v = host || v = host ^ ":443"
            in
            (* "//" too: some servers read what follows as an authority. And
               Connection must not name Host, which would drop it after this
               check. *)
            if target.[0] <> '/' || (String.length target > 1 && target.[1] = '/') then
              refuse 400 "not an origin-form target"
            else if (match header "host" headers with [ v ] -> not (host_ok v) | _ -> true) then
              refuse 400 "not exactly one Host, the connected host"
            else if has_token "connection" "host" headers then refuse 400 "Connection naming Host"
            else if has_token "connection" "upgrade" headers || header "upgrade" headers <> [] then
              refuse 400 "an upgrade"
            else if List.exists (( <> ) "100-continue") expect then refuse 417 "an expectation other than 100-continue"
            else
              match framing ~request:true headers with
              | exception Bad_message (status, why) -> refuse status why
              | req_body -> (
                  (* Hop-by-hop headers are ours to handle (RFC 9110, 7.6.1):
                     Connection, the headers it names (it could name the
                     credential), and the rest; Expect, answered here. *)
                  let named =
                    List.concat_map
                      (fun v -> List.map (fun t -> String.lowercase_ascii (String.trim t)) (String.split_on_char ',' v))
                      (header "connection" headers)
                  in
                  let hop = [ "connection"; "keep-alive"; "proxy-connection"; "te"; "upgrade"; "expect" ] @ named in
                  let close = has_token "connection" "close" headers in
                  let headers =
                    List.filter
                      (fun (k, _) ->
                        let k = String.lowercase_ascii k in
                        not (List.mem k dropped || List.mem k hop))
                      headers
                    @ (match credential with Some (h, v) -> [ (h, v) ] | None -> [])
                    @ if close then [ ("Connection", "close") ] else []
                  in
                  write_head to_up start headers;
                  (* The client waits for this before its body: it would
                     otherwise wait for the host, which waits for the body. *)
                  if expect <> [] && req_body <> Empty then to_down "HTTP/1.1 100 Continue\r\n\r\n";
                  match copy_body ~keep_trailers:false r cbuf to_up req_body with
                  | exception Bad_message (status, why) -> refuse status why
                  | exception End_of_file -> ()
                  | () ->
                      (* Interim (1xx) answers first, then the final one. *)
                      let rec respond () =
                        let rstart, rheaders = read_message_head r ubuf in
                        let status =
                          match String.split_on_char ' ' rstart with
                          | v :: code :: _ when String.starts_with ~prefix:"HTTP/1." v -> int_of_string_opt code
                          | _ -> None
                        in
                        match status with
                        | None -> raise (Bad_message (502, "a malformed answer"))
                        | Some 101 -> raise (Bad_message (502, "a protocol switch"))
                        | Some s when s >= 100 && s < 200 ->
                            write_head to_down rstart rheaders;
                            respond ()
                        | Some s ->
                            let body =
                              if meth = "HEAD" || s = 204 || s = 304 then Empty else framing ~request:false rheaders
                            in
                            log (Printf.sprintf "%s %s %d" meth (path_of target) s);
                            (* What the host said to our credential. *)
                            if credential <> None then
                              on_answer ~meth ~path:(path_of target) s
                                (match header "retry-after" rheaders with
                                | v :: _ when String.for_all value_char v && String.length v <= 64 -> Some (String.trim v)
                                | _ -> None);
                            write_head to_down rstart rheaders;
                            copy_body r ubuf to_down body;
                            body <> Until_close && not (close || has_token "connection" "close" rheaders)
                      in
                      match respond () with
                      | true -> loop ()
                      | false -> ()
                      | exception Bad_message (_, why) -> log ("fail: the host's answer: " ^ why)
                      | exception End_of_file -> ()))
        | [ _; _; v ] when v <> "HTTP/1.1" -> refuse 505 "not HTTP/1.1"
        | _ -> refuse 400 "a malformed request line")
  in
  (* The one place a timeout (a read's or a write's) is caught: it ends the
     connection, whatever was half sent; no close_notify then, which would
     only wait again on the peer that stalled (the sockets are closed when
     the connection's handler returns). *)
  match loop () with
  | () | (exception (Eio.Io _ | Tls_eio.Tls_alert _ | Tls_eio.Tls_failure _)) ->
      shutdown_send ~clock down;
      shutdown_send ~clock up
  | exception Eio.Time.Timeout -> ()

let tls_error = function
  | Tls_eio.Tls_alert a -> Some ("alert " ^ Tls.Packet.alert_type_to_string a)
  | Tls_eio.Tls_failure f -> Some (Fmt.to_to_string Tls.Engine.pp_failure f)
  | End_of_file -> Some "closed during the handshake"
  | Eio.Io _ as e -> Some (Printexc.to_string e)
  | _ -> None

(* A connection to a host the proxy terminates TLS for: its own TLS
   connection to the host first, verified against the public CAs (502 if
   that fails), then 200, then TLS with the client, as the host, with a
   certificate abscind's CA issued; then the plain bytes both ways. *)
let terminate ~clock ~idle ~handshake_timeout ~tls ~credential ~on_answer flow buf upstream s h p =
  let fail what e =
    Log.info (fun m -> m "fail %s %s:%d: %s TLS: %s" s h p what e);
    respond flow 502 "Bad Gateway" []
  in
  match tls with
  | None ->
      (* Misconfigured, not a refusal: said louder. *)
      Log.warn (fun m -> m "no TLS termination configured, yet %s's policy terminates %s" s h);
      fail "no CA for" "the proxy has none"
  | Some t -> (
      match (t.ca (), Tls.Config.client ~authenticator:t.upstream ~alpn_protocols:[ "http/1.1" ] ()) with
      | Error e, _ -> fail "abscind's CA for" e
      | _, Error (`Msg e) -> fail "the host's" e
      | Ok ca, Ok client_config -> (
          let host = Domain_name.(host_exn (of_string_exn h)) in
          (* The whole handshake within the bound: a host trickling it out
             does not stretch it. *)
          match
            Eio.Time.with_timeout_exn clock handshake_timeout (fun () ->
                Tls_eio.client_of_flow client_config ~host upstream)
          with
          | exception Eio.Time.Timeout -> fail "the host's" (Printf.sprintf "no handshake within %g s" handshake_timeout)
          | exception e when tls_error e <> None -> fail "the host's" (Option.get (tls_error e))
          | up -> (
              match leaf t ca h with
              | Error e -> fail "a certificate for" e
              | Ok cert -> (
                  match
                    Tls.Config.server ~certificates:(`Single ([ cert; fst ca ], t.leaf_key)) ~alpn_protocols:[ "http/1.1" ] ()
                  with
                  | Error (`Msg e) -> fail "the client's" e
                  | Ok server_config -> (
                      (* The client starts TLS after our 200: bytes before it
                         are not a handshake we could take over. *)
                      if Eio.Buf_read.buffered_bytes buf > 0 then fail "the client's" "bytes before the 200"
                      else
                        match write ~clock ~idle flow "HTTP/1.1 200 Connection established\r\n\r\n" with
                        | exception (Eio.Io _ | Eio.Time.Timeout) -> ()
                        | () -> (
                            (* The client's whole handshake within the bound;
                               on its expiry we return and the connection is
                               closed (run_server). *)
                            match
                              Eio.Time.with_timeout_exn clock handshake_timeout (fun () ->
                                  Tls_eio.server_of_flow server_config flow)
                            with
                            | exception Eio.Time.Timeout ->
                                Log.info (fun m ->
                                    m "fail %s %s:%d: the client's TLS: no handshake within %g s" s h p handshake_timeout)
                            | exception e when tls_error e <> None ->
                                Log.info (fun m -> m "fail %s %s:%d: the client's TLS: %s" s h p (Option.get (tls_error e)))
                            | down ->
                                Log.info (fun m -> m "terminate %s %s:%d" s h p);
                                forward ~clock ~idle ~credential ~host:h ~on_answer:(on_answer s)
                                  ~log:(fun msg -> Log.info (fun m -> m "%s %s: %s" s h msg))
                                  down up))))))

let handle ~net ~clock ~policy ~address_ok ~resolve ~idle ~handshake_timeout ~on_refused ~on_answer ~tls
    (flow : _ Eio.Net.stream_socket) peer =
  Eio.Switch.run @@ fun sw ->
  let buf = Eio.Buf_read.of_flow flow ~max_size:max_head in
  match Eio.Time.with_timeout_exn clock 10.0 (fun () -> read_head buf) with
  | exception (Eio.Time.Timeout | End_of_file | Eio.Buf_read.Buffer_limit_exceeded | Failure _ | Eio.Io _) ->
      respond flow 400 "Bad Request" []
  | None -> respond flow 400 "Bad Request" []
  | Some (meth, target, headers) -> (
      if meth <> "CONNECT" then (
        Log.info (fun m -> m "refuse %s %s from %a: CONNECT only" (shown meth) (shown target) Eio.Net.Sockaddr.pp peer);
        respond flow 405 "Method Not Allowed" [])
      else
        let policy = policy () in
        match decide policy ~authorization:(List.assoc_opt "proxy-authorization" headers) ~target with
        | Error Unauthenticated ->
            Log.info (fun m -> m "refuse %s from %a: no valid credential" (shown target) Eio.Net.Sockaddr.pp peer);
            respond flow 407 "Proxy Authentication Required" [ ("Proxy-Authenticate", "Basic realm=\"abscind\"") ]
        | Error (Bad_target t) ->
            Log.info (fun m -> m "refuse %s: not a host name and port" (shown t));
            respond flow 400 "Bad Request" []
        | Error (Not_allowed (s, h, p)) ->
            Log.info (fun m -> m "refuse %s %s:%d: not allowed" s h p);
            on_refused s h p `Not_allowed;
            respond flow 403 "Forbidden" []
        | Ok (s, h, p) when p <> 443 && List.exists (fun (sb : sandbox) -> sb.name = s && List.mem h sb.terminate) policy.sandboxes ->
            (* A host whose credential we set, on another port: it would be
               a plain tunnel to where any credential works (S7b). *)
            Log.info (fun m -> m "refuse %s %s:%d: a terminated host on another port" s h p);
            on_refused s h p `Terminated_port;
            respond flow 403 "Forbidden" []
        | Ok (s, h, p) -> (
            match connect ~sw ~net ~clock ~address_ok ~resolve ~policy h p with
            | exception Eio.Io _ | `Failed ->
                Log.info (fun m -> m "fail %s %s:%d: no address answered" s h p);
                respond flow 502 "Bad Gateway" []
            | `Forbidden ->
                Log.info (fun m -> m "refuse %s %s:%d: forbidden address" s h p);
                respond flow 403 "Forbidden" []
            | `Connected upstream -> (
                let sandbox = List.find_opt (fun (sb : sandbox) -> sb.name = s) policy.sandboxes in
                let terminated = match sandbox with Some sb -> List.mem h sb.terminate | None -> false in
                let credential = Option.bind sandbox (fun sb -> sb.credential) in
                if terminated && p = 443 then
                  terminate ~clock ~idle ~handshake_timeout ~tls ~credential ~on_answer flow buf upstream s h p
                else (
                  Log.info (fun m -> m "allow %s %s:%d" s h p);
                  match write ~clock ~idle flow "HTTP/1.1 200 Connection established\r\n\r\n" with
                  | () -> relay ~clock ~idle ~client_src:(Eio.Buf_read.as_flow buf) flow upstream
                  | exception (Eio.Io _ | Eio.Time.Timeout) -> ()))))

(* Connections per peer address, counted before authentication: with an
   internal network per sandbox, per sandbox. *)
let with_peer_slot counts ~max peer f =
  let key = match peer with `Tcp (ip, _) -> canonical ip | _ -> "" in
  let n = Option.value (Hashtbl.find_opt counts key) ~default:0 in
  if n >= max then `Over
  else (
    Hashtbl.replace counts key (n + 1);
    Fun.protect
      ~finally:(fun () ->
        let n = Hashtbl.find counts key - 1 in
        if n = 0 then Hashtbl.remove counts key else Hashtbl.replace counts key n)
      (fun () -> `Done (f ())))

let serve ~net ~clock ~policy ?(address_ok = default_address_ok) ?resolve ?(max_connections = 1024)
    ?(max_per_peer = 64) ?(idle = 600.) ?(handshake_timeout = 30.) ?(on_refused = fun _ _ _ _ -> ()) ?(on_answer = fun _ ~meth:_ ~path:_ _ _ -> ()) ?tls socket =
  let counts = Hashtbl.create 16 in
  let resolve =
    match resolve with
    | Some r -> r
    | None -> fun host port -> Eio.Net.getaddrinfo_stream ~service:(string_of_int port) net host
  in
  Eio.Net.run_server socket ~max_connections
    ~on_error:(fun e -> Log.warn (fun m -> m "connection: %s" (Printexc.to_string e)))
    (fun flow peer ->
      match with_peer_slot counts ~max:max_per_peer peer (fun () ->
                handle ~net ~clock ~policy ~address_ok ~resolve ~idle ~handshake_timeout ~on_refused ~on_answer ~tls flow
                  peer) with
      | `Done () -> ()
      | `Over ->
          Log.info (fun m -> m "refuse a connection from %a: %d already" Eio.Net.Sockaddr.pp peer max_per_peer);
          respond flow 429 "Too Many Requests" [])
