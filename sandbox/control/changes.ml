(* The changes of a sandbox that only control knows of, for the event
   streams. *)

let watchers : (int, string -> Spec.Name.t -> unit) Hashtbl.t = Hashtbl.create 16
let next = ref 0

let watch ~sw f =
  let id = !next in
  incr next;
  Hashtbl.replace watchers id f;
  Eio.Switch.on_release sw (fun () -> Hashtbl.remove watchers id)

let changed ?(event = "update") name = Hashtbl.iter (fun _ f -> f event name) watchers
