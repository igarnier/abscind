(* Control's API, on the stand-in for podman, for tests.

   The real podman is out of their reach: it runs on this machine with live
   sandboxes, and control's commands remove things. The process manager that
   control is given starts the stand-in, by its path, for [podman] and [ip],
   and nothing else; PATH leads nowhere besides. *)

type mgr = [ `Generic | `Unix ]

module Only_standin = struct
  type tag = mgr
  type t = { real : mgr Eio.Process.mgr_ty Eio.Resource.t; program : string; dir : string }

  let pipe t ~sw = Eio.Process.pipe ~sw t.real

  let spawn t ~sw ?cwd ?stdin ?stdout ?stderr ?env:_ ?executable args =
    (match (executable, args) with
    | None, ("podman" | "ip") :: _ -> ()
    | _ ->
        (* Also for [run] to see at its end: a creation turns any exception
           into its error. *)
        let e = "another program than podman: " ^ String.concat " " args in
        Standin_state.update t.dir (fun s -> ({ s with unknown = e :: s.unknown }, ()));
        failwith e);
    (* Nothing of this process's environment. *)
    Eio.Process.spawn ~sw t.real ?cwd ?stdin ?stdout ?stderr ~env:[| "STANDIN=" ^ t.dir |] ~executable:t.program args
end

(* A clock [speed] times as fast, for control's own waits: its limits stay in
   proportion to each other. *)
module Fast = struct
  type t = { real : float Eio.Time.clock_ty Eio.Resource.t; start : float; speed : float }
  type time = float

  let now t = t.start +. ((Eio.Time.now t.real -. t.start) *. t.speed)
  let sleep_until t at = Eio.Time.sleep_until t.real (t.start +. ((at -. t.start) /. t.speed))
end

let fast ~speed real =
  Eio.Resource.T ({ Fast.real; start = Eio.Time.now real; speed }, Eio.Time.Pi.clock (module Fast))

let program = Filename.concat (Filename.dirname (Unix.realpath Sys.executable_name)) "podman_standin.exe"

(* Before any context: a developer's credentials are not for a test, which
   would write them into the stand-in's record. *)
let clear_environment () =
  List.iter (fun v -> Unix.putenv v "") ("CREDENTIALS_DIRECTORY" :: Agent.credential_vars);
  Unix.putenv "PATH" "/nonexistent"

let token = "control-token-" ^ String.make 50 '7'

type t = {
  env : Eio_unix.Stdenv.base;
  ctx : mgr Eio.Process.mgr_ty Context.ctx;
  dir : string;  (** The stand-in's. *)
  port : int;
}

let claude_image = "localhost/abscind-agent-claude:latest"
let vibe_image = "localhost/abscind-agent-vibe:latest"
let proxy_image = "localhost/abscind-proxy:latest"

let images =
  let image n name labels = { Standin_state.image_id = String.make 64 n; names = [ name ]; image_labels = labels } in
  [
    image 'a' claude_image [ ("abscind.protocol", Protocol.number); ("abscind.agents", "claude,mock") ];
    image 'b' vibe_image [ ("abscind.protocol", Protocol.number); ("abscind.agents", "vibe,mock") ];
    image 'c' proxy_image [ ("abscind.proxy-protocol", Protocol.proxy_number) ];
  ]

let fresh = ref 0

let mkdtemp () =
  incr fresh;
  let d = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "abscind-test-%d-%d" (Unix.getpid ()) !fresh) in
  Unix.mkdir d 0o700;
  d

let state t = Standin_state.read t.dir
let change t f = Standin_state.update t.dir (fun s -> (f s, ()))

(* The commands since the beginning, or since [forget], the first one first:
   the [Nth] of a rule counts from there too. *)
let commands t = List.rev (state t).commands
let forget t = change t (fun s -> { s with commands = [] })

(* [f] with a control of its own, which serves on a free port of the loopback:
   no minute loop, no models' refresh. At the end, the stand-in must have known
   all it was asked. *)
let with_control ?(podman_deadline = 30.) ?(speed = 1.) env f =
  let root = mkdtemp () in
  Fun.protect ~finally:(fun () -> Helpers.rm_rf root) @@ fun () ->
  let dir = Filename.concat root "standin" and state_dir = Filename.concat root "control" in
  List.iter (fun d -> Helpers.mkdir_p d 0o700) [ state_dir; dir ^ "/runroot/networks/rootless-netns" ];
  Out_channel.with_open_bin (dir ^ "/runroot/networks/rootless-netns/info.json") (fun oc ->
      output_string oc {|{"DnsForwardIps":["169.254.1.1"]}|});
  Standin_state.update dir (fun s -> ({ s with images }, ()));
  let mgr =
    Eio.Resource.T
      ( { Only_standin.real = (Eio.Stdenv.process_mgr env :> mgr Eio.Process.mgr_ty Eio.Resource.t); program; dir },
        Eio.Process.Pi.mgr (module Only_standin) )
  in
  (* Podman itself does not know this one. *)
  if Eio.Process.parse_out mgr Eio.Buf_read.take_all [ "podman"; "standin"; "hello" ] <> "abscind's stand-in for podman\n" then
    failwith "podman is not the stand-in";
  Eio.Switch.run @@ fun sw ->
  let ctx =
    {
      Context.mgr;
      clock = fast ~speed (Eio.Stdenv.clock env);
      client = Cohttp_eio.Client.make ~https:None (Eio.Stdenv.net env);
      state_dir;
      images = [];
      proxy_image;
      token;
      max_import = 1024 * 1024;
      max_export = 1024 * 1024;
      podman_deadline;
      transfer_deadline = 10.;
      transfer_idle = 10.;
      fs = (Eio.Stdenv.fs env :> Eio.Fs.dir_ty Eio.Path.t);
      injection = true;
      locks = Locks.create ();
      creating = Hashtbl.create 16;
      models = Models_cache.make ~sw ~clock:(Eio.Stdenv.clock env) ~fetch:(fun _ -> Error "no model API in tests");
      podman_run_root = None;
      proxy_dns_not_set = None;
    }
  in
  Helpers.mkdir_p (Policy.egress_dir ctx) 0o700;
  (match Ca.ensure ~dir:(Policy.ca_dir ctx) ~hosts:Agent.ca_hosts with Ok _ -> () | Error e -> failwith e);
  let socket = Eio.Net.listen ~sw ~backlog:32 (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let port = match Eio.Net.listening_addr socket with `Tcp (_, p) -> p | _ -> assert false in
  let server =
    Cohttp_eio.Server.make_response_action
      ~callback:(fun ((conn_sw, _), _) request body -> Api.handle ctx ~conn_sw request body)
      ()
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Cohttp_eio.Server.run ~on_error:(function Websocket.Connection_done -> () | e -> raise e) socket server);
  let t = { env; ctx; dir; port } in
  change t (fun s -> { s with commands = [] });
  let r = f t in
  Alcotest.(check (list string)) "the stand-in knew every command" [] (state t).unknown;
  r

let run f =
  clear_environment ();
  Eio_main.run @@ fun env -> with_control env f

type answer = { status : int; head : string; body : string }

let authorization = ("authorization", "Bearer " ^ token)

(* One request on a connection of its own, its bytes as given here, so that a
   test can send what a client library would not. [whole]: the body too, until
   the end; else only the head, for the answers that go on. *)
let request t ?(whole = true) ?host ?(headers = [ authorization ]) ?(body = "") meth target =
  let host = Option.value host ~default:(Some (Printf.sprintf "127.0.0.1:%d" t.port)) in
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock t.env) 60. @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let flow = Eio.Net.connect ~sw (Eio.Stdenv.net t.env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, t.port)) in
  let headers =
    (match host with Some h -> [ ("host", h) ] | None -> [])
    @ headers
    @ (if List.mem_assoc "connection" headers then [] else [ ("connection", "close") ])
    @ if body = "" && meth = "GET" then [] else [ ("content-length", string_of_int (String.length body)) ]
  in
  Eio.Flow.copy_string
    (Printf.sprintf "%s %s HTTP/1.1\r\n%s\r\n%s" meth target
       (String.concat "" (List.map (fun (k, v) -> Printf.sprintf "%s: %s\r\n" k v) headers))
       body)
    flow;
  let r = Eio.Buf_read.of_flow ~max_size:(16 * 1024 * 1024) flow in
  let rec head acc = match Eio.Buf_read.line r with "" -> String.concat "\n" (List.rev acc) | l -> head (l :: acc) in
  let head = head [] in
  let status = Scanf.sscanf head "HTTP/1.1 %d" Fun.id in
  { status; head; body = (if whole then Eio.Buf_read.take_all r else "") }

let json_headers = [ authorization; ("content-type", "application/json") ]
let put t key spec = request t ~headers:json_headers ~body:(Yojson.Safe.to_string spec) "PUT" ("/v1/sandboxes/" ^ key)
