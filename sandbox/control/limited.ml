(* A command that control waits for, but not for ever. *)

exception Late

type failure = { exited : int option; message : string }

let run mgr ~clock ~limit ~grace ?stdin argv =
  let err = Buffer.create 256 in
  let late = ref false in
  let command () =
    Eio.Switch.run @@ fun sw ->
    let r, w = Eio.Process.pipe ~sw mgr in
    let p =
      Eio.Process.spawn ~sw mgr
        ?stdin:(Option.map Eio.Flow.string_source stdin)
        ~stdout:w ~stderr:(Eio.Flow.buffer_sink err) argv
    in
    Eio.Flow.close w;
    Eio.Fiber.fork_daemon ~sw (fun () ->
        Eio.Time.sleep clock limit;
        late := true;
        Eio.Process.signal p Sys.sigterm;
        `Stop_daemon);
    let out = Eio.Buf_read.(parse_exn take_all) r ~max_size:max_int in
    Eio.Process.await_exn p;
    out
  in
  (* Past the grace, the switch is cancelled, and Eio kills the process
     (SIGKILL) and waits for it. The same bound ends the wait for an output
     that another process keeps open: the switch waits for the copy of stderr
     too. *)
  match Eio.Time.with_timeout_exn clock (limit +. grace) command with
  | out -> if !late then raise Late else Ok out
  | exception Eio.Time.Timeout -> raise Late
  | exception (Eio.Exn.Io _ as e) ->
      if !late then raise Late
      else
        let message = String.trim (Buffer.contents err) in
        Error
          {
            exited = (match e with Eio.Exn.Io (Eio.Process.E (Child_error (`Exited n)), _) -> Some n | _ -> None);
            message = (if message = "" then Printexc.to_string e else message);
          }
