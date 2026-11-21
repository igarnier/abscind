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
    and is the pinned reference it pulled, [name@sha256:...]. The digest is
    that machine's platform variant, so resolve per connection. *)

val resolve_ref :
  ?schedule:Current_cache.Schedule.t ->
  url:string ->
  string ->
  string Current.t
(** [resolve_ref ~url gref] is the commit hash that [gref] (e.g.
    ["refs/heads/master"]) points to in the remote repository [url]
    ([git ls-remote], run locally). *)

val build :
  ?connection:string ->
  ?ignorefile:string ->
  containerfile:string ->
  context:string ->
  build_args:(string * string) list Current.t ->
  Commit.t Current.t ->
  string Current.t
(** [build ~containerfile ~context ~build_args commit] checks out [commit]
    (its tree only: [git archive], into a temporary directory) and runs [podman build] with the given [--build-arg]s. [containerfile],
    [ignorefile] and [context] are paths within the checkout. The result is
    the image ID. *)

val tag : ?connection:string -> tag:string -> string Current.t -> unit Current.t
(** [tag ~tag image] tags the image with ID [image] as [tag]. *)
