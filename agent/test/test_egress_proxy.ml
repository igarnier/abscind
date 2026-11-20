(* The egress proxy: its policy (patterns, credentials, addresses), then
   the proxy itself on loopback, in front of an echo server. *)

let pattern s =
  match Egress_proxy.pattern_of_string s with Ok p -> p | Error e -> Alcotest.fail e

let ip s = Eio_unix.Net.Ipaddr.of_unix (Unix.inet_addr_of_string s)

let policy =
  {
    Egress_proxy.sandboxes =
      [
        { name = "s1"; token = "t1"; allow = [ pattern "api.example.com"; pattern "*.cdn.example.org:8443" ] };
        { name = "s2"; token = "t2"; allow = [ pattern "Other.Example.COM." ] };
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
        [ { name = "s1"; token = "t1"; allow = [ pattern "up.example.com"; pattern "nowhere.example.com" ] } ];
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
        ] );
    ]
