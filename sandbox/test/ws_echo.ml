(* An echo server on the WebSocket module, for Autobahn's test suite
   (sandbox/scripts/autobahn.sh): every message comes back as it came. *)

let () =
  let port = int_of_string Sys.argv.(1) in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let socket =
    Eio.Net.listen ~sw ~backlog:64 ~reuse_addr:true (Eio.Stdenv.net env)
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
  in
  let callback _conn request _body =
    match Websocket.handshake request with
    | Error (status, message) ->
        Cohttp_eio.Server.respond_string ~status ~body:message ()
          |> fun respond -> `Response respond
    | Ok response ->
        `Expert
          ( response,
            fun ic oc ->
              let conn = Websocket.create ~max_message:(64 * 1024 * 1024) Websocket.Server ic oc in
              let rec loop () =
                match Websocket.receive conn with
                | Ok (Websocket.Text t) -> Websocket.send_text conn t; loop ()
                | Ok (Websocket.Binary b) -> Websocket.send_binary conn b; loop ()
                | Error _ -> ()
              in
              (try loop () with Websocket.Closed | Eio.Io _ -> ());
              raise Websocket.Connection_done )
  in
  let server = Cohttp_eio.Server.make_response_action ~callback () in
  Printf.printf "listening on %d\n%!" port;
  Cohttp_eio.Server.run socket server ~on_error:(function
    | Websocket.Connection_done -> ()
    | e -> prerr_endline ("error: " ^ Printexc.to_string e))
