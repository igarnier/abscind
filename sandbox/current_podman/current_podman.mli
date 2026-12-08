(** OCurrent primitives driving Podman.

    Every operation runs the [podman] command-line tool, on the local
    Podman or, given [~connection], on a machine registered with
    [podman system connection add] (for instance a server reached over SSH,
    or the laptop's Podman VM). Results are cached by OCurrent, keyed on
    their inputs: a build is redone only when one of its inputs changes.

    Two kinds of inputs move on their own: image tags and git branches. The
    [resolve_*] operations turn them into pinned values (an image digest, a
    commit hash), re-resolved on the given schedule; downstream steps depend
    on the pinned value, so they rerun exactly when the resolution
    changes. *)

(** {1 The local repository} *)

module Commit : sig
  type t
  (** A commit of a local repository. *)

  val hash : t -> string
  val pp_short : t Fmt.t
end

val head_commit : ?interval:float -> Fpath.t -> Commit.t Current.t
(** [head_commit repo] is the commit HEAD points to in the local repository
    [repo] ([git rev-parse], read again every [interval] seconds, 10 by
    default). *)

(** {1 Podman} *)

val resolve_image :
  ?schedule:Current_cache.Schedule.t ->
  ?connection:string ->
  string ->
  string Current.t
(** [resolve_image tag] pulls [tag] (e.g.
    ["docker.io/library/debian:bookworm-slim"]) on the connection's machine
    and is the tag's multi-architecture index, [name@sha256:...] (see
    {!Index}); for a tag with no index, the image's own digest. It fails
    rather than guess when the registry cannot be asked. *)

(** How [resolve_image] picks the index among an image's repository
    digests, from what [podman manifest inspect] said of each. *)
module Index : sig
  type candidate =
    | Index_listing  (** An index that lists the image. *)
    | Index_other  (** An index that does not. *)
    | Single  (** Refused as a single image: not an index. *)
    | Failed of string  (** Any other failure. *)

  val classify : own:string -> status:int -> stdout:string -> stderr:string -> candidate
  (** [own]: the pulled image's digest; [status], [stdout], [stderr]: the
      inspection's. *)

  val describe : candidate -> string

  val choose :
    (string * candidate) list ->
    ([ `Index of string * string list | `No_index ], string) result
  (** The first index listing the image, with the others that do too;
      [`No_index] only when no candidate failed; otherwise an Error. *)
end

val build :
  ?connection:string ->
  ?ignorefile:string ->
  ?target:string ->
  containerfile:string ->
  context:string ->
  build_args:(string * string) list Current.t ->
  labels:(string * string) list Current.t ->
  Commit.t Current.t ->
  string Current.t
(** [build ~containerfile ~context ~build_args ~labels commit] checks out
    [commit] (its tree only: [git archive], into a temporary directory) and
    runs [podman build] with the given [--build-arg]s and [--label]s, up to
    the stage [target] (default: the last). [containerfile], [ignorefile]
    and [context] are paths within the checkout. The result is the image ID.
    Builds on one connection run one at a time.

    A label whose value changes from one build to the next goes through
    [labels], not through a [LABEL] that takes it from a build argument:
    Podman can keep that one from its cache, with the earlier value. *)

val tag : ?connection:string -> tag:string -> string Current.t -> unit Current.t
(** [tag ~tag image] tags the image with ID [image] as [tag]. *)

val build_op : string
(** The op name builds are recorded under in OCurrent's cache table. *)

val tag_op : string
(** The op name tags are recorded under. *)

val resolve_op : string
(** The op name tag resolutions are recorded under. *)
