(* The egress proxy: its policy (patterns, credentials, addresses), then
   the proxy itself on loopback, in front of an echo server. *)

let pattern s =
  match Egress_proxy.pattern_of_string s with Ok p -> p | Error e -> Alcotest.fail e

let ip s = Eio_unix.Net.Ipaddr.of_unix (Unix.inet_addr_of_string s)

let policy =
  {
    Egress_proxy.sandboxes =
      [
        { name = "s1"; token = "t1"; allow = [ pattern "api.example.com"; pattern "*.cdn.example.org:8443" ]; terminate = []; credential = None };
        { name = "s2"; token = "t2"; allow = [ pattern "Other.Example.COM." ]; terminate = []; credential = None };
      ];
    deny_addresses = [ ip "203.0.114.7"; ip "2a01:db8::1" ];
  }

let basic user pass = "Basic " ^ Base64.encode_string (user ^ ":" ^ pass)

let decision =
  Alcotest.testable
    (fun ppf -> function
      | Ok (s, h, p) -> Fmt.pf ppf "Ok (%s, %s, %d)" s h p
      | Error Egress_proxy.Unauthenticated -> Fmt.string ppf "Unauthenticated"
      | Error (Bad_target t) -> Fmt.pf ppf "Bad_target %s" t
      | Error (Not_allowed (s, h, p)) -> Fmt.pf ppf "Not_allowed (%s, %s, %d)" s h p)
    ( = )

let test_patterns () =
  let ok s expect =
    match Egress_proxy.pattern_of_string s with
    | Ok p -> Alcotest.(check string) s expect (Egress_proxy.pattern_to_string p)
    | Error e -> Alcotest.failf "%s: %s" s e
  in
  ok "api.anthropic.com" "api.anthropic.com";
  ok "API.Anthropic.com." "api.anthropic.com";
  ok "api.anthropic.com:443" "api.anthropic.com";
  ok "registry.npmjs.org:8080" "registry.npmjs.org:8080";
  ok "*.githubusercontent.com" "*.githubusercontent.com";
  ok "127.1.example.com" "127.1.example.com";
  List.iter
    (fun s ->
      match Egress_proxy.pattern_of_string s with
      | Ok _ -> Alcotest.failf "%s: accepted" s
      | Error _ -> ())
    [ ""; "localhost"; "1.2.3.4"; "1.2.3.4:443"; "[::1]:443"; "a..b"; "-a.com"; "a.com:0"; "a.com:70000";
      "a.com:x"; "*"; "*.com.:"; "a b.com"; "**.a.com"; "0x7f.1"; "127.1"; "a.0x1"; "example.123" ]

let test_decide () =
  let d ?(auth = Some (basic "s1" "t1")) target = Egress_proxy.decide policy ~authorization:auth ~target in
  let check msg expect got = Alcotest.check decision msg expect got in
  check "allowed" (Ok ("s1", "api.example.com", 443)) (d "api.example.com:443");
  check "case and dot" (Ok ("s1", "api.example.com", 443)) (d "API.example.com.:443");
  check "other port" (Error (Not_allowed ("s1", "api.example.com", 80))) (d "api.example.com:80");
  check "subdomain" (Ok ("s1", "a.b.cdn.example.org", 8443)) (d "a.b.cdn.example.org:8443");
  check "not the domain itself" (Error (Not_allowed ("s1", "cdn.example.org", 8443))) (d "cdn.example.org:8443");
  check "suffix is not a subdomain" (Error (Not_allowed ("s1", "evilcdn.example.org", 8443)))
    (d "evilcdn.example.org:8443");
  check "another sandbox's host" (Error (Not_allowed ("s1", "other.example.com", 443))) (d "other.example.com:443");
  check "the other sandbox" (Ok ("s2", "other.example.com", 443))
    (d ~auth:(Some (basic "s2" "t2")) "other.example.com:443");
  check "no port" (Error (Bad_target "api.example.com")) (d "api.example.com");
  check "IP literal" (Error (Bad_target "93.184.216.34:443")) (d "93.184.216.34:443");
  check "IPv6 literal" (Error (Bad_target "[::1]:443")) (d "[::1]:443");
  check "no credential" (Error Unauthenticated) (d ~auth:None "api.example.com:443");
  check "wrong token" (Error Unauthenticated) (d ~auth:(Some (basic "s1" "t2")) "api.example.com:443");
  check "token prefix" (Error Unauthenticated) (d ~auth:(Some (basic "s1" "t")) "api.example.com:443");
  check "unknown sandbox" (Error Unauthenticated) (d ~auth:(Some (basic "s3" "t1")) "api.example.com:443");
  check "not basic" (Error Unauthenticated) (d ~auth:(Some "Bearer t1") "api.example.com:443");
  check "bad base64" (Error Unauthenticated) (d ~auth:(Some "Basic !!!") "api.example.com:443");
  check "scheme case" (Ok ("s1", "api.example.com", 443))
    (d ~auth:(Some ("basic " ^ Base64.encode_string "s1:t1")) "api.example.com:443")

let test_policy_json () =
  let json = Egress_proxy.policy_to_json policy in
  (match Egress_proxy.policy_of_json json with
  | Ok p -> Alcotest.(check bool) "round trip" true (Egress_proxy.policy_to_json p = json)
  | Error e -> Alcotest.fail e);
  let dup =
    `Assoc
      [
        ( "sandboxes",
          `List
            (List.init 2 (fun _ ->
                 `Assoc [ ("name", `String "s"); ("token", `String "t"); ("allow", `List []) ])) );
      ]
  in
  match Egress_proxy.policy_of_json dup with
  | Ok _ -> Alcotest.fail "duplicate names accepted"
  | Error _ -> ()

let test_addresses () =
  let v4 = ip and v6 = ip in
  let ok msg expect a = Alcotest.(check bool) msg expect (Egress_proxy.default_address_ok a) in
  ok "public" true (v4 "93.184.216.34");
  ok "loopback" false (v4 "127.0.0.1");
  ok "metadata" false (v4 "169.254.169.254");
  ok "10/8" false (v4 "10.1.2.3");
  ok "172.16/12" false (v4 "172.31.0.1");
  ok "172.32 is public" true (v4 "172.32.0.1");
  ok "192.168/16" false (v4 "192.168.1.1");
  ok "100.64/10" false (v4 "100.100.0.1");
  ok "0/8" false (v4 "0.0.0.0");
  ok "multicast" false (v4 "224.0.0.1");
  ok "v6 public" true (v6 "2606:4700::1111");
  ok "v6 loopback" false (v6 "::1");
  ok "v6 unspecified" false (v6 "::");
  ok "v6 link-local" false (v6 "fe80::1");
  ok "v6 unique local" false (v6 "fd00::1");
  ok "v6 multicast" false (v6 "ff02::1");
  ok "mapped loopback" false (v6 "::ffff:127.0.0.1");
  ok "mapped public" true (v6 "::ffff:93.184.216.34");
  ok "192.0.0/24" false (v4 "192.0.0.8");
  ok "TEST-NET-1" false (v4 "192.0.2.1");
  ok "TEST-NET-2" false (v4 "198.51.100.1");
  ok "TEST-NET-3" false (v4 "203.0.113.1");
  ok "benchmarking" false (v4 "198.19.0.1");
  ok "198.20 is public" true (v4 "198.20.0.1");
  ok "v6 site-local" false (v6 "fec0::1");
  ok "v6 documentation" false (v6 "2001:db8::1");
  ok "compatible private" false (v6 "::10.0.0.1");
  ok "compatible public" true (v6 "::93.184.216.34");
  ok "NAT64 private" false (v6 "64:ff9b::10.0.0.1");
  ok "NAT64 public" true (v6 "64:ff9b::93.184.216.34");
  ok "6to4 private" false (v6 "2002:c0a8:0101::1");
  ok "6to4 public" true (v6 "2002:5db8:d822::1")

(* {1 The proxy, on loopback} *)

let read_head buf =
  let status = Eio.Buf_read.line buf in
  let rec skip () = if Eio.Buf_read.line buf <> "" then skip () in
  skip ();
  status

(* [f request]: [request text k] sends [text] to the proxy and calls [k
   status flow buf] with the response's status line, the connection and
   its reader past the response head. *)
let with_proxy ?address_ok ?(deny = []) ?max_per_peer ?idle f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = env#net in
  let loopback port = `Tcp (Eio.Net.Ipaddr.V4.loopback, port) in
  (* An echo server: everything back, then end of stream. *)
  let upstream = Eio.Net.listen ~sw ~backlog:8 ~reuse_addr:true net (loopback 0) in
  let up_port = match Eio.Net.listening_addr upstream with `Tcp (_, p) -> p | _ -> assert false in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Net.run_server upstream ~on_error:raise (fun flow _ ->
          Eio.Flow.copy flow flow;
          Eio.Flow.shutdown flow `Send));
  let proxy = Eio.Net.listen ~sw ~backlog:8 ~reuse_addr:true net (loopback 0) in
  let proxy_port = match Eio.Net.listening_addr proxy with `Tcp (_, p) -> p | _ -> assert false in
  let resolve host _ = if host = "up.example.com" then [ loopback up_port ] else [] in
  let policy () =
    {
      Egress_proxy.sandboxes =
        [ { name = "s1"; token = "t1"; allow = [ pattern "up.example.com"; pattern "nowhere.example.com" ]; terminate = []; credential = None } ];
      deny_addresses = deny;
    }
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Egress_proxy.serve ~net ~clock:env#clock ~policy ?address_ok ~resolve ?max_per_peer ?idle proxy);
  let request text k =
    Eio.Switch.run @@ fun sw ->
    let flow = Eio.Net.connect ~sw net (loopback proxy_port) in
    Eio.Flow.copy_string text flow;
    let buf = Eio.Buf_read.of_flow flow ~max_size:65536 in
    k (read_head buf) flow buf
  in
  f ~clock:env#clock request

let connect_req ?(auth = basic "s1" "t1") ?(early = "") target =
  Printf.sprintf "CONNECT %s HTTP/1.1\r\nHost: %s\r\nProxy-Authorization: %s\r\n\r\n%s" target target auth early

(* Bytes sent right after the request head (before the 200, as a TLS
   client may) reach the destination; both directions carry on until
   each side ends. *)
let test_tunnel () =
  with_proxy ~address_ok:(fun _ -> true) @@ fun ~clock:_ request ->
  request (connect_req ~early:"early;" "up.example.com:443") @@ fun status flow buf ->
  Alcotest.(check string) "status" "HTTP/1.1 200 Connection established" status;
  Eio.Flow.copy_string "later" flow;
  Eio.Flow.shutdown flow `Send;
  Alcotest.(check string) "echoed" "early;later" (Eio.Buf_read.take_all buf)

let status_of request text = request text (fun status _ _ -> status)

let test_refusals () =
  with_proxy ~address_ok:(fun _ -> true) @@ fun ~clock:_ request ->
  let s = status_of request in
  Alcotest.(check string) "no credential" "HTTP/1.1 407 Proxy Authentication Required"
    (s "CONNECT up.example.com:443 HTTP/1.1\r\n\r\n");
  Alcotest.(check string) "wrong token" "HTTP/1.1 407 Proxy Authentication Required"
    (s (connect_req ~auth:(basic "s1" "nope") "up.example.com:443"));
  Alcotest.(check string) "not allowed" "HTTP/1.1 403 Forbidden" (s (connect_req "elsewhere.example.com:443"));
  Alcotest.(check string) "other port" "HTTP/1.1 403 Forbidden" (s (connect_req "up.example.com:80"));
  Alcotest.(check string) "plain HTTP" "HTTP/1.1 405 Method Not Allowed"
    (s "GET http://up.example.com/ HTTP/1.1\r\nHost: up.example.com\r\n\r\n");
  Alcotest.(check string) "garbage" "HTTP/1.1 400 Bad Request" (s "hello\r\n\r\n");
  Alcotest.(check string) "unresolvable" "HTTP/1.1 502 Bad Gateway" (s (connect_req "nowhere.example.com:443"))

let test_address_refused () =
  (* The default address check: the allowed name leads to loopback. *)
  (with_proxy @@ fun ~clock:_ request ->
   Alcotest.(check string) "loopback refused" "HTTP/1.1 403 Forbidden"
     (status_of request (connect_req "up.example.com:443")));
  (* Denied by the policy, whatever the class. *)
  with_proxy ~address_ok:(fun _ -> true) ~deny:[ ip "::ffff:127.0.0.1" ] @@ fun ~clock:_ request ->
  Alcotest.(check string) "denied address" "HTTP/1.1 403 Forbidden"
    (status_of request (connect_req "up.example.com:443"))

(* Connections beyond the per-peer limit are refused before anything else. *)
let test_peer_limit () =
  with_proxy ~address_ok:(fun _ -> true) ~max_per_peer:2 @@ fun ~clock:_ request ->
  let tunnel k = request (connect_req "up.example.com:443") (fun status _ _ -> k status) in
  tunnel @@ fun s1 ->
  tunnel @@ fun s2 ->
  tunnel @@ fun s3 ->
  Alcotest.(check (list string)) "statuses"
    [ "HTTP/1.1 200 Connection established"; "HTTP/1.1 200 Connection established"; "HTTP/1.1 429 Too Many Requests" ]
    [ s1; s2; s3 ];
  ()

(* An idle tunnel is closed: the client sees the end of the stream. *)
let test_idle () =
  with_proxy ~address_ok:(fun _ -> true) ~idle:0.2 @@ fun ~clock request ->
  request (connect_req "up.example.com:443") @@ fun status _ buf ->
  Alcotest.(check string) "status" "HTTP/1.1 200 Connection established" status;
  let t0 = Eio.Time.now clock in
  Alcotest.(check string) "closed, nothing sent" "" (Eio.Buf_read.take_all buf);
  Alcotest.(check bool) "after the idle time" true (Eio.Time.now clock -. t0 >= 0.15)

(* {1 TLS termination, on loopback}

   A "public" CA (what the proxy trusts for real hosts) and a TLS echo
   server, api.example.com, under it; abscind's CA (constrained to
   api.example.com), which the proxy issues certificates with. *)

let pt t = Option.get (Ptime.of_float_s t)
let dn cn = [ X509.Distinguished_name.(Relative_distinguished_name.singleton (CN (Common_name.v cn))) ]

let make_ca ?constrain cn =
  let key = X509.Private_key.generate `P256 in
  let now = Unix.gettimeofday () in
  let extensions =
    X509.Extension.(
      empty
      |> add Basic_constraints (true, (true, None))
      |> add Key_usage (true, [ `Key_cert_sign ])
      |> fun e ->
      match constrain with
      | None -> e
      | Some h -> add Name_constraints (true, ([ (X509.General_name.B (DNS, [ h ]), 0, None) ], [])) e)
  in
  let req = Result.get_ok (X509.Signing_request.create (dn cn) key) in
  let cert =
    Result.get_ok
      (X509.Signing_request.sign req ~valid_from:(pt (now -. 60.)) ~valid_until:(pt (now +. 86400.)) ~extensions key
         (dn cn))
  in
  (cert, key)

let issue (ca_cert, ca_key) host =
  let key = X509.Private_key.generate `P256 in
  let now = Unix.gettimeofday () in
  let extensions =
    X509.Extension.(
      empty
      |> add Subject_alt_name (false, X509.General_name.(singleton DNS [ host ]))
      |> add Ext_key_usage (false, [ `Server_auth ]))
  in
  let req = Result.get_ok (X509.Signing_request.create (dn host) key) in
  let cert =
    Result.get_ok
      (X509.Signing_request.sign req ~valid_from:(pt (now -. 60.)) ~valid_until:(pt (now +. 86400.)) ~extensions
         ca_key (X509.Certificate.subject ca_cert))
  in
  (cert, key)

let trusting certs = X509.Authenticator.chain_of_trust ~time:(fun () -> Ptime.of_float_s (Unix.gettimeofday ())) certs
let host_name h = Domain_name.(host_exn (of_string_exn h))

(* A small HTTP/1.1 side for the tests: a head, then a body framed by
   Content-Length or chunked. *)
let http_line buf =
  let l = Eio.Buf_read.line buf in
  if String.ends_with ~suffix:"\r" l then String.sub l 0 (String.length l - 1) else l

let http_head buf =
  let start = http_line buf in
  let rec headers acc =
    match http_line buf with
    | "" -> List.rev acc
    | l ->
        let i = String.index l ':' in
        headers ((String.lowercase_ascii (String.sub l 0 i), String.trim (String.sub l (i + 1) (String.length l - i - 1))) :: acc)
  in
  (start, headers [])

let http_chunk buf =
  let size = int_of_string ("0x" ^ http_line buf) in
  if size = 0 then (
    ignore (http_line buf);
    None)
  else
    let data = Eio.Buf_read.take size buf in
    ignore (http_line buf);
    Some data

let http_body buf headers =
  match (List.assoc_opt "content-length" headers, List.assoc_opt "transfer-encoding" headers) with
  | Some n, _ -> Eio.Buf_read.take (int_of_string n) buf
  | None, Some "chunked" ->
      let b = Buffer.create 64 in
      let rec go () = match http_chunk buf with Some d -> Buffer.add_string b d; go () | None -> () in
      go ();
      Buffer.contents b
  | _ -> ""

let test_terminate () =
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = env#net in
  let loopback port = `Tcp (Eio.Net.Ipaddr.V4.loopback, port) in
  let port_of s = match Eio.Net.listening_addr s with `Tcp (_, p) -> p | _ -> assert false in
  let public = make_ca "public CA" in
  let abscind = make_ca ~constrain:"api.example.com" "abscind CA" in
  (* The real host: TLS (its certificate under the public CA), HTTP/1.1,
     keep-alive. It answers with the credential headers it got and the
     body; /stream is a chunked event stream whose second event waits for
     [go_on]. *)
  let up_cert, up_key = issue public "api.example.com" in
  let up_config =
    Result.get_ok (Tls.Config.server ~certificates:(`Single ([ up_cert ], up_key)) ~alpn_protocols:[ "http/1.1" ] ())
  in
  let go_on, set_go_on = Eio.Promise.create () in
  let upstream = Eio.Net.listen ~sw ~backlog:8 ~reuse_addr:true net (loopback 0) in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Net.run_server upstream ~on_error:(fun _ -> ()) (fun flow _ ->
          let t = Tls_eio.server_of_flow up_config flow in
          let buf = Eio.Buf_read.of_flow t ~max_size:65536 in
          let rec serve () =
            match http_head buf with
            | exception End_of_file -> ()
            | start, headers ->
                let body = http_body buf headers in
                let path = List.nth (String.split_on_char ' ' start) 1 in
                if String.starts_with ~prefix:"/status/" path then
                  let code = String.sub path 8 3 in
                  Eio.Flow.copy_string
                    (Printf.sprintf "HTTP/1.1 %s X\r\n%sContent-Length: 0\r\n\r\n" code
                       (if code = "429" then "Retry-After: 30\r\n" else ""))
                    t
                else if path = "/stream" then (
                  Eio.Flow.copy_string
                    "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nTransfer-Encoding: chunked\r\n\r\n" t;
                  Eio.Flow.copy_string "b\r\ndata: one\n\n\r\n" t;
                  Eio.Promise.await go_on;
                  Eio.Flow.copy_string "b\r\ndata: two\n\n\r\n0\r\n\r\n" t)
                else (
                  let get k = Option.value (List.assoc_opt k headers) ~default:"-" in
                  let answer = Printf.sprintf "auth=%s key=%s body=%s" (get "authorization") (get "x-api-key") body in
                  Eio.Flow.copy_string
                    (Printf.sprintf "HTTP/1.1 200 OK\r\nContent-Length: %d\r\n\r\n%s" (String.length answer) answer)
                    t);
                serve ()
          in
          serve ()));
  let resolve _ _ = [ loopback (port_of upstream) ] in
  let policy () =
    {
      Egress_proxy.sandboxes =
        [
          {
            name = "s1";
            token = "t1";
            allow = [ pattern "api.example.com"; pattern "api.example.com:8443"; pattern "plain.example.com" ];
            terminate = [ "api.example.com" ];
            credential = Some ("authorization", "Bearer REAL");
          };
        ];
      deny_addresses = [];
    }
  in
  let answers = ref [] in
  let on_answer s ~meth ~path status retry = answers := (s ^ " " ^ meth ^ " " ^ path, status, retry) :: !answers in
  let refusals = ref [] in
  let on_refused s h p reason =
    let r = match reason with `Not_allowed -> "not allowed" | `Terminated_port -> "terminated port" in
    refusals := Printf.sprintf "%s %s:%d %s" s h p r :: !refusals
  in
  let proxy ~upstream_trust =
    let socket = Eio.Net.listen ~sw ~backlog:8 ~reuse_addr:true net (loopback 0) in
    let tls = Egress_proxy.termination ~ca:(fun () -> Ok abscind) ~upstream:(trusting [ upstream_trust ]) in
    Eio.Fiber.fork_daemon ~sw (fun () ->
        Egress_proxy.serve ~net ~clock:env#clock ~policy ~address_ok:(fun _ -> true) ~resolve ~on_answer ~on_refused ~tls socket);
    port_of socket
  in
  let good = proxy ~upstream_trust:(fst public) in
  let wrong = proxy ~upstream_trust:(fst (make_ca "another CA")) in
  (* CONNECT, then [k status flow] on the raw connection. *)
  let via port target k =
    Eio.Switch.run @@ fun sw ->
    let flow = Eio.Net.connect ~sw net (loopback port) in
    Eio.Flow.copy_string (connect_req target) flow;
    (* The head byte by byte: nothing after it may be read here. *)
    let line () =
      let b = Buffer.create 64 in
      let c = Cstruct.create 1 in
      let rec go () =
        Eio.Flow.read_exact flow c;
        match Cstruct.get_char c 0 with
        | '\n' -> Buffer.contents b
        | '\r' -> go ()
        | ch -> Buffer.add_char b ch; go ()
      in
      go ()
    in
    let status = line () in
    let rec skip () = if line () <> "" then skip () in
    if String.length status >= 12 && String.sub status 9 3 = "200" then skip ();
    k status flow
  in
  let tls_client ~trust ~host flow =
    let config =
      Result.get_ok (Tls.Config.client ~authenticator:(trusting [ trust ]) ~alpn_protocols:[ "h2"; "http/1.1" ] ())
    in
    Tls_eio.client_of_flow config ~host:(host_name host) flow
  in
  let request t buf text =
    Eio.Flow.copy_string text t;
    let status, headers = http_head buf in
    (status, http_body buf headers)
  in
  let epoch t = match Tls_eio.epoch t with Ok e -> e | Error () -> Alcotest.fail "no epoch" in
  let issuer (e : Tls.Core.epoch_data) =
    match e.peer_certificate with
    | Some c ->
        X509.Distinguished_name.make_pp ~format:`OpenSSL () Format.str_formatter (X509.Certificate.issuer c);
        Format.flush_str_formatter ()
    | None -> "none"
  in
  let check_answer what expected (status, body) =
    Alcotest.(check string) (what ^ ": status") "HTTP/1.1 200 OK" status;
    Alcotest.(check string) what expected body
  in
  (* Terminated: the client trusts abscind's CA only, sees abscind's
     certificate and http/1.1; the host sees our credential, never the
     sandbox's; several requests on one connection; bodies sized and
     chunked; a stream arrives as it comes. *)
  via good "api.example.com:443" (fun status flow ->
      Alcotest.(check string) "terminated: 200" "HTTP/1.1 200 Connection established" status;
      let t = tls_client ~trust:(fst abscind) ~host:"api.example.com" flow in
      let e = epoch t in
      Alcotest.(check string) "issued by abscind" "CN = abscind CA" (issuer e);
      Alcotest.(check (option string)) "ALPN" (Some "http/1.1") e.alpn_protocol;
      let buf = Eio.Buf_read.of_flow t ~max_size:65536 in
      check_answer "the sandbox's credentials replaced" "auth=Bearer REAL key=- body="
        (request t buf
           "GET /v1/models HTTP/1.1\r\nHost: api.example.com\r\nAuthorization: Bearer sk-ant-oat01-PLACEHOLDER\r\nX-Api-Key: placeholder\r\n\r\n");
      check_answer "keep-alive, a sized body, no credential sent" "auth=Bearer REAL key=- body=abc"
        (request t buf "POST /v1/messages HTTP/1.1\r\nHost: api.example.com\r\nContent-Length: 3\r\n\r\nabc");
      check_answer "a chunked body" "auth=Bearer REAL key=- body=wikipedia"
        (request t buf
           "POST /v1/messages HTTP/1.1\r\nHost: api.example.com\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nwiki\r\n5\r\npedia\r\n0\r\n\r\n");
      Eio.Flow.copy_string "GET /stream HTTP/1.1\r\nHost: api.example.com\r\n\r\n" t;
      let status, headers = http_head buf in
      Alcotest.(check string) "stream: status" "HTTP/1.1 200 OK" status;
      Alcotest.(check (option string)) "stream: chunked" (Some "chunked") (List.assoc_opt "transfer-encoding" headers);
      (* The first event before the host sends the second. *)
      Alcotest.(check (option string)) "the first event, on its own" (Some "data: one\n\n") (http_chunk buf);
      Eio.Promise.resolve set_go_on ();
      Alcotest.(check (option string)) "the second" (Some "data: two\n\n") (http_chunk buf);
      Alcotest.(check (option string)) "the end" None (http_chunk buf);
      check_answer "and the connection still serves" "auth=Bearer REAL key=- body="
        (request t buf "GET / HTTP/1.1\r\nHost: api.example.com\r\n\r\n"));
  (* What the host says to the credential is reported, Retry-After with
     it. *)
  answers := [];
  via good "api.example.com:443" (fun _ flow ->
      let t = tls_client ~trust:(fst abscind) ~host:"api.example.com" flow in
      let buf = Eio.Buf_read.of_flow t ~max_size:65536 in
      List.iter
        (fun p -> ignore (request t buf (Printf.sprintf "GET %s HTTP/1.1\r\nHost: api.example.com\r\n\r\n" p)))
        [ "/status/401"; "/status/429"; "/" ]);
  Alcotest.(check (list (triple string int (option string))))
    "answers reported"
    [ ("s1 GET /status/401", 401, None); ("s1 GET /status/429", 429, Some "30"); ("s1 GET /", 200, None) ]
    (List.rev !answers);
  (* S7b: a terminated host on another port, even allowed, is refused, not
     tunnelled. *)
  refusals := [];
  via good "api.example.com:8443" (fun status _ ->
      Alcotest.(check string) "a terminated host on another port" "HTTP/1.1 403 Forbidden" status);
  via good "other.example.net:443" (fun status _ ->
      Alcotest.(check string) "a host not allowed" "HTTP/1.1 403 Forbidden" status);
  Alcotest.(check (list string))
    "refusals reported, with their reason"
    [ "s1 api.example.com:8443 terminated port"; "s1 other.example.net:443 not allowed" ]
    (List.rev !refusals);
  (* Refused on a terminated connection: another version, an upgrade. *)
  via good "api.example.com:443" (fun _ flow ->
      let t = tls_client ~trust:(fst abscind) ~host:"api.example.com" flow in
      let buf = Eio.Buf_read.of_flow t ~max_size:65536 in
      let status, _ = request t buf "GET / HTTP/1.0\r\nHost: api.example.com\r\n\r\n" in
      Alcotest.(check string) "HTTP/1.0" "HTTP/1.1 505 HTTP Version Not Supported" status);
  via good "api.example.com:443" (fun _ flow ->
      let t = tls_client ~trust:(fst abscind) ~host:"api.example.com" flow in
      let buf = Eio.Buf_read.of_flow t ~max_size:65536 in
      let status, _ =
        request t buf "GET / HTTP/1.1\r\nHost: api.example.com\r\nConnection: Upgrade\r\nUpgrade: websocket\r\n\r\n"
      in
      Alcotest.(check string) "an upgrade" "HTTP/1.1 400 Bad Request" status);
  (* Ways a sandbox might slip a credential of its own past the proxy:
     refused, or dropped. *)
  let refused what text =
    via good "api.example.com:443" (fun _ flow ->
        let t = tls_client ~trust:(fst abscind) ~host:"api.example.com" flow in
        let buf = Eio.Buf_read.of_flow t ~max_size:65536 in
        let status, _ = request t buf text in
        Alcotest.(check string) what "HTTP/1.1 400 Bad Request" status)
  in
  (* S1: only the connected host, in origin form: another Host, two, none,
     or an absolute target could be routed elsewhere with our credential. *)
  refused "a foreign Host" "GET / HTTP/1.1\r\nHost: other.example.net\r\n\r\n";
  refused "two Hosts" "GET / HTTP/1.1\r\nHost: api.example.com\r\nHost: other.example.net\r\n\r\n";
  refused "no Host" "GET / HTTP/1.1\r\nAccept: */*\r\n\r\n";
  refused "an absolute-form target" "GET http://other.example.net/ HTTP/1.1\r\nHost: api.example.com\r\n\r\n";
  refused "a target starting with //" "GET //other.example.net/x HTTP/1.1\r\nHost: api.example.com\r\n\r\n";
  refused "Connection naming Host" "GET / HTTP/1.1\r\nHost: api.example.com\r\nConnection: keep-alive, Host\r\n\r\n";
  refused "an authority-form target" "GET other.example.net:443 HTTP/1.1\r\nHost: api.example.com\r\n\r\n";
  via good "api.example.com:443" (fun _ flow ->
      let t = tls_client ~trust:(fst abscind) ~host:"api.example.com" flow in
      let buf = Eio.Buf_read.of_flow t ~max_size:65536 in
      check_answer "Host with its port, any case" "auth=Bearer REAL key=- body="
        (request t buf "GET / HTTP/1.1\r\nHost: API.example.com:443\r\n\r\n"));
  refused "a tab before a header name" "GET / HTTP/1.1\r\nHost: api.example.com\r\n\tAuthorization: Bearer theirs\r\n\r\n";
  refused "a bare CR in a value" "GET / HTTP/1.1\r\nHost: api.example.com\r\nX-A: x\rAuthorization: Bearer theirs\r\n\r\n";
  refused "a folded line" "GET / HTTP/1.1\r\nHost: api.example.com\r\nX-A: x\r\n Authorization: Bearer theirs\r\n\r\n";
  refused "a name that is not a token" "GET / HTTP/1.1\r\nHost: api.example.com\r\nAuth(orization): x\r\n\r\n";
  refused "a control character in the target" "GET /\001 HTTP/1.1\r\nHost: api.example.com\r\n\r\n";
  via good "api.example.com:443" (fun _ flow ->
      let t = tls_client ~trust:(fst abscind) ~host:"api.example.com" flow in
      let buf = Eio.Buf_read.of_flow t ~max_size:65536 in
      (* A trailer is dropped: the host sees the body and our credential,
         and the connection goes on. *)
      check_answer "a credential as a trailer, dropped" "auth=Bearer REAL key=- body=abc"
        (request t buf
           "POST / HTTP/1.1\r\nHost: api.example.com\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n0\r\nAuthorization: Bearer theirs\r\n\r\n");
      (* Connection naming the credential: hop-by-hop, removed, ours set. *)
      check_answer "Connection: Authorization" "auth=Bearer REAL key=- body="
        (request t buf "GET / HTTP/1.1\r\nHost: api.example.com\r\nConnection: Authorization\r\n\r\n");
      (* Expect: 100-continue: answered by the proxy, then the body. *)
      Eio.Flow.copy_string
        "POST / HTTP/1.1\r\nHost: api.example.com\r\nContent-Length: 2\r\nExpect: 100-continue\r\n\r\n" t;
      let status, _ = http_head buf in
      Alcotest.(check string) "100 Continue" "HTTP/1.1 100 Continue" status;
      Eio.Flow.copy_string "ok" t;
      let status, headers = http_head buf in
      check_answer "then the answer" "auth=Bearer REAL key=- body=ok" (status, http_body buf headers));
  (* A client that does not trust abscind's CA fails its handshake. *)
  via good "api.example.com:443" (fun _ flow ->
      match tls_client ~trust:(fst public) ~host:"api.example.com" flow with
      | _ -> Alcotest.fail "a client not trusting abscind's CA got through"
      | exception (Tls_eio.Tls_failure _ | Tls_eio.Tls_alert _ | End_of_file | Eio.Io _) -> ());
  (* The real host's certificate not trusted by the proxy: 502, before
     anything reaches the client. *)
  via wrong "api.example.com:443" (fun status _ ->
      Alcotest.(check string) "untrusted host: 502" "HTTP/1.1 502 Bad Gateway" status);
  (* Not terminated: a plain tunnel; the client sees the host's own
     certificate, and nothing is set on its requests. *)
  via good "plain.example.com:443" (fun status flow ->
      Alcotest.(check string) "tunnel: 200" "HTTP/1.1 200 Connection established" status;
      (* The host's certificate is for api.example.com. *)
      let t = tls_client ~trust:(fst public) ~host:"api.example.com" flow in
      Alcotest.(check string) "the host's own certificate" "CN = public CA" (issuer (epoch t));
      let buf = Eio.Buf_read.of_flow t ~max_size:65536 in
      check_answer "untouched" "auth=Bearer mine key=- body="
        (request t buf "GET / HTTP/1.1\r\nHost: plain.example.com\r\nAuthorization: Bearer mine\r\n\r\n"))

let test_terminate_json () =
  let p =
    Egress_proxy.policy_of_json
      (`Assoc
        [
          ( "sandboxes",
            `List
              [
                `Assoc
                  [
                    ("name", `String "s"); ("token", `String "t"); ("allow", `List [ `String "API.Example.com" ]);
                    ("terminate", `List [ `String "API.Example.com." ]);
                  ];
              ] );
        ])
  in
  (match p with
  | Ok { sandboxes = [ s ]; _ } -> Alcotest.(check (list string)) "normalized" [ "api.example.com" ] s.terminate
  | _ -> Alcotest.fail "terminate not parsed");
  match
    Egress_proxy.policy_of_json
      (`Assoc
        [
          ( "sandboxes",
            `List
              [
                `Assoc
                  [
                    ("name", `String "s"); ("token", `String "t"); ("allow", `List []);
                    ("terminate", `List [ `String "*.example.com" ]);
                  ];
              ] );
        ])
  with
  | Ok _ -> Alcotest.fail "a wildcard in terminate"
  | Error _ -> ()
  ;
  let with_credential c =
    Egress_proxy.policy_of_json
      (`Assoc
        [
          ( "sandboxes",
            `List [ `Assoc [ ("name", `String "s"); ("token", `String "t"); ("allow", `List []); ("credential", c) ] ] );
        ])
  in
  (match with_credential (`Assoc [ ("header", `String "authorization"); ("value", `String "Bearer x") ]) with
  | Ok { sandboxes = [ s ]; _ } ->
      Alcotest.(check (option (pair string string))) "credential" (Some ("authorization", "Bearer x")) s.credential
  | _ -> Alcotest.fail "credential not parsed");
  List.iter
    (fun (what, c) ->
      match with_credential c with
      | Ok _ -> Alcotest.failf "accepted: %s" what
      | Error e ->
          let contains h n =
            let lh = String.length h and ln = String.length n in
            let rec at i = i + ln <= lh && (String.sub h i ln = n || at (i + 1)) in
            at 0
          in
          if contains e "SECRET" then Alcotest.failf "the error quotes the credential: %s" what)
    [
      ("CR LF in the value", `Assoc [ ("header", `String "authorization"); ("value", `String "Bearer SECRET\r\nX: y") ]);
      ("an uppercase header", `Assoc [ ("header", `String "Authorization"); ("value", `String "Bearer SECRET") ]);
      ("an empty value", `Assoc [ ("header", `String "authorization"); ("value", `String "") ]);
      ("not an object", `String "Bearer SECRET");
    ]

let () =
  Alcotest.run "egress_proxy"
    [
      ( "policy",
        [
          Alcotest.test_case "patterns" `Quick test_patterns;
          Alcotest.test_case "decide" `Quick test_decide;
          Alcotest.test_case "json" `Quick test_policy_json;
          Alcotest.test_case "addresses" `Quick test_addresses;
        ] );
      ( "proxy",
        [
          Alcotest.test_case "tunnel" `Quick test_tunnel;
          Alcotest.test_case "refusals" `Quick test_refusals;
          Alcotest.test_case "address refused" `Quick test_address_refused;
          Alcotest.test_case "peer limit" `Quick test_peer_limit;
          Alcotest.test_case "idle" `Quick test_idle;
          Alcotest.test_case "terminate" `Quick test_terminate;
          Alcotest.test_case "terminate (json)" `Quick test_terminate_json;
        ] );
    ]
