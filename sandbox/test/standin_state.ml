(* What the stand-in for podman (podman_standin.ml) keeps between two of its
   runs, in a directory of the test's, and what a test asks of it. *)

type container = {
  id : string;
  name : string;
  image : string;  (** As [run] was given it. *)
  image_id : string;
  options : (string * string) list;  (** Of [run], in order; a flag has "". *)
  command : string list;  (** After the image. *)
  labels : (string * string) list;  (** Its image's too, as Podman has them. *)
  created : int;
  port : int option;  (** The host's, published for 8787. *)
  state : string;  (** Podman's: "created", "running", "paused", "exited". *)
  networks : string list;
  log : (float * string) list;
}

type image = { image_id : string; names : string list; image_labels : (string * string) list }
type network = { network : string; network_labels : (string * string) list; dns : string list }
type volume = { volume : string; volume_labels : (string * string) list }

type how =
  | Fail of string  (** Nothing done; on stderr, with Podman's 125. *)
  | Hang  (** Nothing done, until it is killed. *)
  | Work_then_hang  (** Done as if well, then as [Hang]. *)
  | Warn of string  (** Done well, with that on stderr. *)
  | Slow of float  (** Done well, after that many seconds. *)
  | Work_then_fail of string
      (** Done, and an error all the same. A [run] leaves its container
          "created", never started, as Podman does when the program or the port
          is not to be had. *)

(* The rule is for the [Nth] of [commands], for that one and all after it, or
   for each whose arguments, joined by spaces, contain [Words]. The first rule
   that applies counts. *)
type which = Nth of int | From of int | Words of string

type rule = { which : which; how : how; deaf : bool  (** SIGTERM does not end it. *) }
type command = { args : string list; stdin : string }

type t = {
  containers : container list;
  images : image list;
  networks : network list;
  volumes : volume list;
  secrets : string list;
  rules : rule list;
  commands : command list;  (** The latest first; a test may empty it. *)
  serial : int;  (** Of all commands ever: no two containers have the same id. *)
  unknown : string list;  (** What the stand-in had no answer for. *)
}

let empty =
  { containers = []; images = []; networks = []; volumes = []; secrets = []; rules = []; commands = []; serial = 0; unknown = [] }

let file dir = Filename.concat dir "state"

let read dir : t =
  match In_channel.with_open_bin (file dir) Marshal.from_channel with
  | t -> t
  | exception Sys_error _ -> empty

(* [f] on the state, alone: control runs commands at the same time. Written
   whole and renamed, since a command can be killed at any point. *)
let update dir f =
  let lock = Unix.openfile (Filename.concat dir "lock") [ Unix.O_RDWR; O_CREAT; O_CLOEXEC ] 0o600 in
  Fun.protect ~finally:(fun () -> Unix.close lock) @@ fun () ->
  Unix.lockf lock Unix.F_LOCK 0;
  let t, r = f (read dir) in
  let temporary = file dir ^ ".new" in
  Out_channel.with_open_bin temporary (fun oc -> Marshal.to_channel oc (t : t) []);
  Sys.rename temporary (file dir);
  r
