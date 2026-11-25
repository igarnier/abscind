(* The egress policy shared by the proxy and control (Q3): its codec, and
   the one place its pattern rules differed between the two. *)

let pattern s = match Egress_policy.pattern_of_string s with Ok p -> p | Error e -> failwith e
let ip s = Eio_unix.Net.Ipaddr.of_unix (Unix.inet_addr_of_string s)

(* policy_to_json, then policy_of_json: the same policy, every field set. *)
let test_round_trip () =
  let policy =
    {
      Egress_policy.sandboxes =
        [
          {
            name = "abscind-0123456789abcdef";
            token = "t0k3n";
            allow = [ pattern "example.com"; pattern "*.example.org:8443"; pattern "api.anthropic.com" ];
            terminate = [ "api.anthropic.com" ];
            credential = Some ("authorization", "Bearer x");
          };
          { name = "abscind-fedcba9876543210"; token = "other"; allow = []; terminate = []; credential = None };
        ];
      deny_addresses = [ ip "192.0.2.1"; ip "2001:db8::1" ];
    }
  in
  let json = Egress_policy.policy_to_json policy in
  match Egress_policy.policy_of_json json with
  | Error e -> Alcotest.fail e
  | Ok back ->
      Alcotest.(check string) "the same JSON again" (Yojson.Safe.to_string json)
        (Yojson.Safe.to_string (Egress_policy.policy_to_json back));
      Alcotest.(check (list string)) "names" [ "abscind-0123456789abcdef"; "abscind-fedcba9876543210" ]
        (List.map (fun (s : Egress_policy.sandbox) -> s.name) back.sandboxes);
      Alcotest.(check (list string)) "patterns, normalized"
        [ "example.com"; "*.example.org:8443"; "api.anthropic.com" ]
        (List.map Egress_policy.pattern_to_string (List.hd back.sandboxes).allow)

(* Where control's copy (Spec.egress_pattern) and the proxy's differed: a
   port of more than 5 characters ("000443"), which the proxy took for 443
   and control refused. The one rule refuses it. *)
let test_port_digits () =
  let ok s = Result.is_ok (Egress_policy.pattern_of_string s) in
  Alcotest.(check bool) "00443 (5 characters)" true (ok "example.com:00443");
  Alcotest.(check bool) "000443 (6 characters)" false (ok "example.com:000443");
  Alcotest.(check bool) "65535" true (ok "example.com:65535");
  Alcotest.(check bool) "65536" false (ok "example.com:65536")

let () =
  Alcotest.run "egress_policy"
    [
      ( "policy",
        [ Alcotest.test_case "round trip" `Quick test_round_trip; Alcotest.test_case "port digits" `Quick test_port_digits ] );
    ]
