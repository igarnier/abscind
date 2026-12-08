(* The headers access is decided on, as agentd and control read them
   (Http_util, 7x9tz96c). *)

let request headers = Http.Request.make ~meth:`GET ~headers:(Http.Header.of_list headers) "/"

let check name read header cases =
  List.iter
    (fun (value, expected) ->
      Alcotest.(check (option string)) (Printf.sprintf "%s %S" name value) expected (read (request [ (header, value) ])))
    cases;
  Alcotest.(check (option string)) (name ^ ", none") None (read (request []))

let host () =
  check "Host" Http_util.host_name "host"
    [
      ("localhost", Some "localhost"); ("LocalHost:8787", Some "localhost"); ("127.0.0.1:80", Some "127.0.0.1");
      ("[::1]", Some "::1"); ("[::1]:8787", Some "::1"); (" localhost ", Some "localhost");
      (* Nothing that is not a loopback name reads as one. *)
      ("localhost.example.com", Some "localhost.example.com"); ("[::1", Some "[::1"); ("::1", Some ""); ("", Some "");
    ]

let bearer () =
  check "Authorization" Http_util.bearer_token "authorization"
    [
      ("Bearer abc", Some "abc"); ("bearer abc", Some "abc"); ("BEARER  abc ", Some "abc"); ("Bearer", None);
      ("Bearer ", None); ("Bearer   ", None); ("Basic abc", None); ("abc", None); ("Bearerabc", None);
    ]

let media () =
  check "Content-Type" Http_util.media_type "content-type"
    [
      ("application/json", Some "application/json"); ("Application/JSON; charset=utf-8", Some "application/json");
      ("application/json ;x", Some "application/json"); ("text/plain; application/json", Some "text/plain"); ("", Some "");
    ]

let () =
  Alcotest.run "http_util"
    [
      ( "access headers",
        [
          Alcotest.test_case "host" `Quick host; Alcotest.test_case "bearer token" `Quick bearer;
          Alcotest.test_case "media type" `Quick media;
        ] );
    ]
