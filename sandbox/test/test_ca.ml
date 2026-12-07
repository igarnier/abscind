(* abscind's CA: generation, its files, its name constraint, as OpenSSL
   (what Node verifies with) sees it. *)

let tmpdir () = Filename.temp_dir "abscind-ca-test-" ""
let ok = function Ok v -> v | Error e -> Alcotest.failf "unexpected error: %s" e
let cert dir = X509.Certificate.decode_pem (In_channel.with_open_bin (Ca.cert_file dir) In_channel.input_all) |> Result.get_ok
let perm path = (Unix.stat path).Unix.st_perm land 0o777

let created () =
  let dir = Filename.concat (tmpdir ()) "ca" in
  Alcotest.(check bool) "created" true (ok (Ca.ensure ~dir ~hosts:[ "api.anthropic.com" ]) = `Created);
  Alcotest.(check int) "key 0600" 0o600 (perm (Ca.key_file dir));
  Alcotest.(check int) "dir 0700" 0o700 (perm dir);
  let c = cert dir in
  Alcotest.(check (list string)) "constraint" [ "api.anthropic.com" ] (Ca.permitted c);
  (match X509.Extension.find Basic_constraints (X509.Certificate.extensions c) with
  | Some (true, (true, Some 0)) -> ()
  | _ -> Alcotest.fail "not a CA with path length 0");
  Alcotest.(check bool) "kept" true (ok (Ca.ensure ~dir ~hosts:[ "api.anthropic.com" ]) = `Kept);
  let before = In_channel.with_open_bin (Ca.cert_file dir) In_channel.input_all in
  Alcotest.(check bool) "other hosts: remade" true
    (ok (Ca.ensure ~dir ~hosts:[ "api.anthropic.com"; "api.example.com" ]) = `Created);
  Alcotest.(check (list string)) "new constraint" [ "api.anthropic.com"; "api.example.com" ] (Ca.permitted (cert dir));
  Alcotest.(check bool) "a new certificate" true
    (before <> In_channel.with_open_bin (Ca.cert_file dir) In_channel.input_all);
  (* A key that is not the certificate's: remade. *)
  Sys.remove (Ca.key_file dir);
  Alcotest.(check bool) "no key: remade" true
    (ok (Ca.ensure ~dir ~hosts:[ "api.anthropic.com"; "api.example.com" ]) = `Created)

let no_hosts () =
  match Ca.ensure ~dir:(tmpdir ()) ~hosts:[] with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "a CA without a name constraint"

(* A leaf for [host], signed by the CA in [dir] with openssl, then
   verified by openssl against the CA alone. *)
let openssl_verifies dir host =
  let run cmd = Sys.command (cmd ^ " > /dev/null 2>&1") = 0 in
  let q = Filename.quote in
  let leaf = Filename.concat dir host in
  let ext = leaf ^ ".ext" in
  Out_channel.with_open_text ext (fun oc -> Printf.fprintf oc "subjectAltName=DNS:%s\n" host);
  let made =
    run
      (Printf.sprintf
         "openssl req -new -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes -keyout %s -subj /CN=%s -out %s"
         (q (leaf ^ ".key")) host (q (leaf ^ ".csr")))
    && run
         (Printf.sprintf "openssl x509 -req -in %s -CA %s -CAkey %s -days 1 -extfile %s -out %s"
            (q (leaf ^ ".csr")) (q (Ca.cert_file dir)) (q (Ca.key_file dir)) (q ext) (q (leaf ^ ".pem")))
  in
  if not made then Alcotest.failf "openssl could not sign a leaf for %s" host;
  run
    (Printf.sprintf "openssl verify -x509_strict -CAfile %s -verify_hostname %s %s" (q (Ca.cert_file dir)) host
       (q (leaf ^ ".pem")))

let name_constraint () =
  if Sys.command "command -v openssl > /dev/null" <> 0 then Alcotest.skip ();
  let dir = Filename.concat (tmpdir ()) "ca" in
  ignore (ok (Ca.ensure ~dir ~hosts:[ "api.anthropic.com" ]));
  Alcotest.(check bool) "a permitted host" true (openssl_verifies dir "api.anthropic.com");
  Alcotest.(check bool) "another host, even with the CA's key" false (openssl_verifies dir "www.example.com")

(* A sandbox's copy (46c9xkd0): what it trusts, against the present CA. *)
let copies () =
  let top = tmpdir () in
  let dir = Filename.concat top "ca" and copy = Filename.concat top "copy.pem" in
  let hosts = [ "api.anthropic.com" ] in
  Alcotest.(check bool) "no CA to copy" true (Result.is_error (Ca.copy ~dir copy));
  Alcotest.(check bool) "and no copy" false (Sys.file_exists copy);
  ignore (ok (Ca.ensure ~dir ~hosts));
  ok (Ca.copy ~dir copy);
  Alcotest.(check int) "0644, the agent reads it" 0o644 (perm copy);
  let outdated state =
    Ca.outdated ~present:(Option.get (Ca.read (Ca.cert_file dir))) ~copy:(Ca.read copy) ~state
  in
  Alcotest.(check bool) "the present one" false (outdated "running");
  let inode = (Unix.stat copy).st_ino in
  (* Rotated as the README says: both files deleted. *)
  Sys.remove (Ca.cert_file dir);
  Sys.remove (Ca.key_file dir);
  Alcotest.(check bool) "remade" true (ok (Ca.ensure ~dir ~hosts) = `Created);
  Alcotest.(check bool) "an earlier one" true (outdated "running");
  ok (Ca.copy ~dir copy);
  Alcotest.(check bool) "copied again" false (outdated "running");
  (* A container that has the old file mounted keeps it. *)
  let inode' = (Unix.stat copy).st_ino in
  Alcotest.(check bool) "another file" true (inode' <> inode);
  ok (Ca.copy ~dir copy);
  Alcotest.(check int) "the same certificate: not written again" inode' (Unix.stat copy).st_ino

(* Files that cannot be written (as on a full disk): this program again, as
   a child that may write none of any size. *)
let child_copy = "copy-without-room"

let no_room () =
  let top = tmpdir () in
  let dir = Filename.concat top "ca" and copy = Filename.concat top "copy.pem" in
  let hosts = [ "api.anthropic.com" ] in
  ignore (ok (Ca.ensure ~dir ~hosts));
  ok (Ca.copy ~dir copy);
  let before = Ca.read copy in
  Sys.remove (Ca.key_file dir);
  ignore (ok (Ca.ensure ~dir ~hosts));
  let status =
    Sys.command
      (Printf.sprintf "trap '' XFSZ; ulimit -f 0; exec %s" (Filename.quote_command Sys.executable_name [ child_copy; dir; copy ]))
  in
  Alcotest.(check int) "an Error" 3 status;
  Alcotest.(check bool) "the old copy whole" true (before <> None && Ca.read copy = before);
  Alcotest.(check (list string)) "no temporary file" [ "ca"; "copy.pem" ]
    (List.sort compare (Array.to_list (Sys.readdir top)))

let outdated () =
  List.iter
    (fun (state, copy, expected) ->
      Alcotest.(check bool)
        (Printf.sprintf "%s, %s" state (Option.value copy ~default:"no copy"))
        expected
        (Ca.outdated ~present:"present" ~copy ~state))
    [
      ("running", None, false); ("running", Some "present", false); ("running", Some "earlier", true);
      ("paused", None, false); ("paused", Some "present", false); ("paused", Some "earlier", true);
      ("exited", None, false); ("exited", Some "present", false); ("exited", Some "earlier", false);
      ("creating", Some "earlier", false); ("deleting", Some "earlier", false);
    ]

let () =
  match Sys.argv with
  | [| _; c; dir; copy |] when c = child_copy -> exit (match Ca.copy ~dir copy with Error _ -> 3 | Ok () -> 0)
  | _ -> ()

let () =
  Alcotest.run "ca"
    [
      ( "ca",
        [
          Alcotest.test_case "created, kept, remade" `Quick created;
          Alcotest.test_case "no hosts, no CA" `Quick no_hosts;
          Alcotest.test_case "a sandbox's copy" `Quick copies;
          Alcotest.test_case "a copy that cannot be written" `Quick no_room;
          Alcotest.test_case "which sandboxes trust another" `Quick outdated;
          Alcotest.test_case "the name constraint holds (openssl)" `Quick name_constraint;
        ] );
    ]
