(** The changes of a sandbox that only control knows of, and Podman has no
    event for: the end of its creation ("creating" is ours, not Podman's), its
    being set aside or taken up again (also when that failed), an
    ["update"]; a problem appearing or disappearing, ["problems"]. The table of those who watch is this module's alone. *)

val changed : ?event:string -> Spec.Name.t -> unit
(** Tells every watcher, of the sandbox of that name; ["update"] by
    default. *)

val watch : sw:Eio.Switch.t -> (string -> Spec.Name.t -> unit) -> unit
(** [watch ~sw f]: [f event name] at each change, until [sw] ends. [f] must
    not wait: it runs in the operation that made the change. *)
