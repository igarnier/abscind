(* Proxy_dns (esjw7m12): the server control names on its proxy's network,
   and what a lookup in the proxy says. api_check does it with Podman. *)

let strings = Alcotest.(result (list string) string)

let forwarders () =
  let check = Alcotest.check strings in
  check "podman 6.2's file" (Ok [ "169.254.1.1" ])
    (Proxy_dns.forwarders
       {|{"IPAddresses":["169.254.2.1","fc00::3"],"DnsForwardIps":["169.254.1.1"],"MapGuestIps":["169.254.1.2","fc00::2"]}|});
  let refused what text = Alcotest.(check bool) what true (Result.is_error (Proxy_dns.forwarders text)) in
  refused "none" {|{"DnsForwardIps":[]}|};
  refused "no field" {|{"IPAddresses":["169.254.2.1"]}|};
  refused "null" {|{"DnsForwardIps":null}|};
  refused "a flag, not an address" {|{"DnsForwardIps":["--dns-drop=1.1.1.1"]}|};
  refused "a name" {|{"DnsForwardIps":["169.254.1.1","localhost"]}|};
  refused "a number" {|{"DnsForwardIps":[1]}|};
  refused "cut short" {|{"DnsForwardIps":["169|};
  refused "empty" ""

let servers () =
  let check = Alcotest.check strings in
  check "none named" (Ok []) (Proxy_dns.servers {|[{"name":"n","dns_enabled":true}]|});
  check "some" (Ok [ "169.254.1.1"; "9.9.9.9" ]) (Proxy_dns.servers {|[{"network_dns_servers":["169.254.1.1","9.9.9.9"]}]|});
  Alcotest.(check bool) "no network" true (Result.is_error (Proxy_dns.servers "[]"))

(* [ensure] on these, with the updates it made. *)
let ensure ?(update = Ok ()) ~want have =
  let updates = ref [] in
  let r =
    Proxy_dns.ensure
      ~forwarders:(fun () -> want)
      ~servers:(fun () -> have)
      ~update:(fun args ->
        updates := args :: !updates;
        update)
  in
  (r, !updates)

let test_ensure () =
  let is what expected updates (r, u) =
    Alcotest.(check bool) what true (expected r);
    Alcotest.(check (list (list string))) (what ^ ": the updates") updates u
  in
  let f = "169.254.1.1" in
  let set before = function Proxy_dns.Set s -> s.now = [ f ] && s.before = before | _ -> false in
  let not_set = function Proxy_dns.Not_set _ -> true | _ -> false in
  is "a network without a server" (set []) [ [ "--dns-add"; f ] ] (ensure ~want:(Ok [ f ]) (Ok []));
  is "one that has it" (( = ) Proxy_dns.Unchanged) [] (ensure ~want:(Ok [ f ]) (Ok [ f ]));
  is "another server" (set [ "9.9.9.9" ]) [ [ "--dns-add"; f; "--dns-drop"; "9.9.9.9" ] ]
    (ensure ~want:(Ok [ f ]) (Ok [ "9.9.9.9" ]));
  is "one too many" (set [ f; "9.9.9.9" ]) [ [ "--dns-drop"; "9.9.9.9" ] ] (ensure ~want:(Ok [ f ]) (Ok [ f; "9.9.9.9" ]));
  is "two, in another order" (( = ) Proxy_dns.Unchanged) [] (ensure ~want:(Ok [ f; "fc00::2" ]) (Ok [ "fc00::2"; f ]));
  is "the forwarder unreadable" not_set [] (ensure ~want:(Error "no file") (Ok [ "9.9.9.9" ]));
  is "the network unreadable" not_set [] (ensure ~want:(Ok [ f ]) (Error "no network"));
  is "the update refused" not_set [ [ "--dns-add"; f ] ] (ensure ~update:(Error "no") ~want:(Ok [ f ]) (Ok []))

let lookups () =
  let is what expected r = Alcotest.(check bool) what true (expected (Proxy_dns.lookup_of r)) in
  let unknown = function Proxy_dns.Unknown _ -> true | _ -> false in
  is "found" (( = ) Proxy_dns.Resolves) (Ok "getent: 0\n");
  is "not found" (( = ) Proxy_dns.Fails) (Ok "getent: 2\n");
  is "too long" (( = ) Proxy_dns.Fails) (Ok "getent: 124\n");
  is "no getent" unknown (Ok "getent: 127\n");
  is "nothing said" unknown (Ok "");
  is "podman exec failed" unknown (Error "container state improper")

let steps () =
  let open Proxy_dns in
  let run lookups =
    List.fold_left
      (fun (s, acc) l ->
        let s, a = step s l in
        (s, a :: acc))
      (initial, []) lookups
    |> snd |> List.rev
  in
  let check what lookups expected = Alcotest.(check bool) what true (run lookups = expected) in
  let no = Unknown "exec failed" in
  check "one failure is not reported" [ Fails; Resolves ] [ Nothing; Clear { reported = false } ];
  check "reported from the second, at each" [ Fails; Fails; Fails; Resolves; Resolves ]
    [ Nothing; Report { first = true }; Report { first = false }; Clear { reported = true }; Clear { reported = false } ];
  check "an exec that fails neither raises nor clears" [ no; no; no; Fails; no; Fails; no ]
    [ Nothing; Nothing; Nothing; Nothing; Nothing; Report { first = true }; Nothing ];
  let soon lookups = confirm_soon (List.fold_left (fun s l -> fst (step s l)) initial lookups) in
  let check what lookups expected = Alcotest.(check bool) ("again soon: " ^ what) expected (soon lookups) in
  check "at first" [] false;
  check "a first failure" [ Fails ] true;
  check "a second" [ Fails; Fails ] false;
  check "once only" [ Fails; no ] false;
  check "no lookup" [ no ] false;
  check "a first failure again" [ Fails; Resolves; Fails ] true

let () =
  Alcotest.run "proxy_dns"
    [
      ( "proxy_dns",
        [
          Alcotest.test_case "Podman's forwarders" `Quick forwarders;
          Alcotest.test_case "a network's servers" `Quick servers;
          Alcotest.test_case "the network's servers made the forwarders" `Quick test_ensure;
          Alcotest.test_case "what a lookup says" `Quick lookups;
          Alcotest.test_case "failures in a row" `Quick steps;
        ] );
    ]
