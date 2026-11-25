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

(* read_policy degrades per sandbox: no entry, bad or newer, freezes the
   others' rules or keeps a deleted sandbox admitted. *)
let entry ?(extra = []) name allow =
  `Assoc ([ ("name", `String name); ("token", `String ("t-" ^ name)); ("allow", `List (List.map (fun a -> `String a) allow)) ] @ extra)

let names (r : Egress_policy.read) = List.map (fun (s : Egress_policy.sandbox) -> s.name) r.policy.sandboxes
let dropped (r : Egress_policy.read) = List.map (fun (d : Egress_policy.dropped) -> Option.value d.entry ~default:"-") r.dropped

let read json = match Egress_policy.read_policy json with Ok r -> r | Error e -> Alcotest.failf "whole policy refused: %s" e

let test_per_sandbox () =
  let doc ?(top = []) entries = `Assoc ([ ("sandboxes", `List entries) ] @ top) in
  let r = read (doc [ entry "a" [ "example.com" ]; entry "bad" [ "not a host" ]; entry "c" [ "*.example.org" ] ]) in
  Alcotest.(check (list string)) "a bad entry: the others read" [ "a"; "c" ] (names r);
  Alcotest.(check (list string)) "and it is said" [ "bad" ] (dropped r);
  let r = read (doc [ entry "a" []; entry ~extra:[ ("version", `Int 2); ("restrict", `Bool true) ] "newer" [] ]) in
  Alcotest.(check (list string)) "an entry of a newer format: dropped" [ "a" ] (names r);
  Alcotest.(check (list string)) "said" [ "newer" ] (dropped r);
  let r = read (doc [ entry "a" []; entry "twice" []; entry "twice" [ "example.com" ] ]) in
  Alcotest.(check (list string)) "a name given twice: both dropped" [ "a" ] (names r);
  Alcotest.(check (list string)) "said once" [ "twice" ] (dropped r);
  let r = read (doc [ `String "nonsense"; entry "a" [] ]) in
  Alcotest.(check (list string)) "an entry without a name" [ "a" ] (names r);
  Alcotest.(check (list string)) "said, unnamed" [ "-" ] (dropped r);
  let r = read (doc [ entry ~extra:[ ("someday", `String "x") ] "a" [] ]) in
  Alcotest.(check (list string)) "unknown fields ignored" [ "a" ] (names r);
  let r = read (doc ~top:[ ("version", `Int 2) ] [ entry "a" [] ]) in
  Alcotest.(check int) "a newer file: read, its version said" 2 r.version;
  Alcotest.(check (list string)) "as far as known" [ "a" ] (names r);
  let whole what json = Alcotest.(check bool) what true (Result.is_error (Egress_policy.read_policy json)) in
  whole "a bad deny address refuses the whole policy" (doc ~top:[ ("denyAddresses", `List [ `String "nope" ]) ] [ entry "a" [] ]);
  whole "no sandboxes list" (`Assoc []);
  whole "a bad version" (doc ~top:[ ("version", `String "2") ] []);
  (* The strict reader, control's check: anything dropped is an Error. *)
  let strict what json = Alcotest.(check bool) what true (Result.is_error (Egress_policy.policy_of_json json)) in
  strict "strict: a bad entry" (doc [ entry "a" []; entry "bad" [ "not a host" ] ]);
  strict "strict: a newer file" (doc ~top:[ ("version", `Int 2) ] [ entry "a" [] ])

let () =
  Alcotest.run "egress_policy"
    [
      ( "policy",
        [
          Alcotest.test_case "round trip" `Quick test_round_trip;
          Alcotest.test_case "port digits" `Quick test_port_digits;
          Alcotest.test_case "per sandbox" `Quick test_per_sandbox;
        ] );
    ]
