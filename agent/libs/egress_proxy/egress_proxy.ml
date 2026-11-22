let src = Logs.Src.create "egress" ~doc:"The sandboxes' egress proxy"

module Log = (val Logs.src_log src : Logs.LOG)

(* {1 Policy} *)

type host_pattern = Exact of string | Subdomains_of of string
type pattern = { host : host_pattern; port : int }
type sandbox = { name : string; token : string; allow : pattern list; terminate : string list }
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
            Ok { name; token; allow; terminate }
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
                 [
                   ("name", `String s.name);
                   ("token", `String s.token);
                   ("allow", `List (List.map (fun p -> `String (pattern_to_string p)) s.allow));
                   ("terminate", `List (List.map (fun h -> `String h) s.terminate));
                 ])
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
          Eio.Flow.write dst [ Cstruct.sub b 0 n ];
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
  with Eio.Io _ | Tls_eio.Tls_alert _ | Tls_eio.Tls_failure _ -> ()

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
let terminate ~clock ~idle ~tls flow buf upstream s h p =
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
          match Tls_eio.client_of_flow client_config ~host upstream with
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
                        match Eio.Flow.copy_string "HTTP/1.1 200 Connection established\r\n\r\n" flow with
                        | exception Eio.Io _ -> ()
                        | () -> (
                            match Tls_eio.server_of_flow server_config flow with
                            | exception e when tls_error e <> None ->
                                Log.info (fun m -> m "fail %s %s:%d: the client's TLS: %s" s h p (Option.get (tls_error e)))
                            | down ->
                                Log.info (fun m -> m "terminate %s %s:%d" s h p);
                                relay ~clock ~idle ~client_src:down down up))))))

let handle ~net ~clock ~policy ~address_ok ~resolve ~idle ~on_refused ~tls (flow : _ Eio.Net.stream_socket) peer =
  Eio.Switch.run @@ fun sw ->
  let buf = Eio.Buf_read.of_flow flow ~max_size:max_head in
  match Eio.Time.with_timeout_exn clock 10.0 (fun () -> read_head buf) with
  | exception (Eio.Time.Timeout | End_of_file | Eio.Buf_read.Buffer_limit_exceeded | Failure _ | Eio.Io _) ->
      respond flow 400 "Bad Request" []
  | None -> respond flow 400 "Bad Request" []
  | Some (meth, target, headers) -> (
      if meth <> "CONNECT" then (
        Log.info (fun m -> m "refuse %s %s from %a: CONNECT only" meth target Eio.Net.Sockaddr.pp peer);
        respond flow 405 "Method Not Allowed" [])
      else
        let policy = policy () in
        match decide policy ~authorization:(List.assoc_opt "proxy-authorization" headers) ~target with
        | Error Unauthenticated ->
            Log.info (fun m -> m "refuse %s from %a: no valid credential" target Eio.Net.Sockaddr.pp peer);
            respond flow 407 "Proxy Authentication Required" [ ("Proxy-Authenticate", "Basic realm=\"abscind\"") ]
        | Error (Bad_target t) ->
            Log.info (fun m -> m "refuse %s: not a host name and port" t);
            respond flow 400 "Bad Request" []
        | Error (Not_allowed (s, h, p)) ->
            Log.info (fun m -> m "refuse %s %s:%d: not allowed" s h p);
            on_refused s h p;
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
                let terminated =
                  List.exists (fun (sb : sandbox) -> sb.name = s && List.mem h sb.terminate) policy.sandboxes
                in
                if terminated && p = 443 then terminate ~clock ~idle ~tls flow buf upstream s h p
                else (
                  Log.info (fun m -> m "allow %s %s:%d" s h p);
                  match Eio.Flow.copy_string "HTTP/1.1 200 Connection established\r\n\r\n" flow with
                  | () -> relay ~clock ~idle ~client_src:(Eio.Buf_read.as_flow buf) flow upstream
                  | exception Eio.Io _ -> ()))))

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
    ?(max_per_peer = 64) ?(idle = 600.) ?(on_refused = fun _ _ _ -> ()) ?tls socket =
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
                handle ~net ~clock ~policy ~address_ok ~resolve ~idle ~on_refused ~tls flow peer) with
      | `Done () -> ()
      | `Over ->
          Log.info (fun m -> m "refuse a connection from %a: %d already" Eio.Net.Sockaddr.pp peer max_per_peer);
          respond flow 429 "Too Many Requests" [])
