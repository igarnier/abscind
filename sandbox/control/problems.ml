(* The problems of each sandbox, for its record and the event stream. *)

open Helpers

(* --- Problems ----------------------------------------------------------------

   What went wrong for a sandbox, for its record ([problems]) and the event
   stream, so that a client can tell a person: a refused host
   ("egress-refused"), the egress proxy down ("proxy-down"). Each has a key,
   its kind and its subject, unique in a sandbox's list and stable while
   the problem lasts; a repeat updates [last] and [count]. An event
   ("problems") when a key appears or disappears, never for a repeat. Kept
   in memory only: a restart of control drops them until they recur. A
   module-level table: control runs on a single domain. *)

type problem = {
  kind : string;
  problem_key : string;
  since : float;
  mutable last : float;
  mutable count : int;
  problem_detail : (string * Yojson.Safe.t) list;
  message : string;  (** For a person; never a credential. *)
}

let problems : (Spec.Name.t, (string, problem) Hashtbl.t) Hashtbl.t = Hashtbl.create 16

(* At most this many refused hosts listed per sandbox: an agent probing
   hosts does not grow control's memory without bound. The refusals of
   hosts beyond are counted in one more entry, "egress-refused-more". *)
let max_refused = 64

let problems_json name =
  match Hashtbl.find_opt problems name with
  | None -> `List []
  | Some t ->
      `List
        (Hashtbl.to_seq_values t |> List.of_seq
        |> List.sort (fun a b -> compare (a.since, a.problem_key) (b.since, b.problem_key))
        |> List.map (fun p ->
               `Assoc
                 ([
                    ("key", `String p.problem_key); ("kind", `String p.kind);
                    ("since", `String (iso8601 p.since)); ("last", `String (iso8601 p.last));
                    ("count", `Int p.count); ("message", `String p.message);
                  ]
                 @ if p.problem_detail = [] then [] else [ ("detail", `Assoc p.problem_detail) ])))

let raise_problem (name : Spec.Name.t) ~kind ~key ?(detail = []) message =
  let t =
    match Hashtbl.find_opt problems name with
    | Some t -> t
    | None ->
        let t = Hashtbl.create 4 in
        Hashtbl.replace problems name t;
        t
  in
  let now = Unix.gettimeofday () in
  match Hashtbl.find_opt t key with
  | Some p ->
      p.last <- now;
      p.count <- p.count + 1
  | None ->
      let refused = Hashtbl.fold (fun _ p n -> if p.kind = "egress-refused" then n + 1 else n) t 0 in
      let kind, key, detail, message =
        if kind = "egress-refused" && refused >= max_refused then
          ( "egress-refused-more", "egress-refused-more", [],
            Printf.sprintf
              "The agent tried more hosts outside this sandbox's egress.allow than are listed (%d); this entry \
               counts the refusals of the others."
              max_refused )
        else (kind, key, detail, message)
      in
      match Hashtbl.find_opt t key with
      | Some p ->
          p.last <- now;
          p.count <- p.count + 1
      | None ->
          Hashtbl.replace t key { kind; problem_key = key; since = now; last = now; count = 1; problem_detail = detail; message };
          Logs.info (fun m -> m "%s: problem %s" (name :> string) key);
          Changes.changed ~event:"problems" name

(* Drops the problems of NAME that [f] selects, with an event if any. *)
let clear_problems (name : Spec.Name.t) f =
  match Hashtbl.find_opt problems name with
  | None -> ()
  | Some t ->
      let gone = Hashtbl.fold (fun k p acc -> if f p then k :: acc else acc) t [] in
      List.iter (Hashtbl.remove t) gone;
      if Hashtbl.length t = 0 then Hashtbl.remove problems name;
      if gone <> [] then (
        Logs.info (fun m -> m "%s: cleared %s" (name :> string) (String.concat ", " gone));
        Changes.changed ~event:"problems" name)

(* The same for every sandbox. *)
let clear_problems_everywhere f =
  Hashtbl.to_seq_keys problems |> List.of_seq |> List.iter (fun name -> clear_problems name f)

(* A deleted sandbox's go without an event: Podman's remove event says it. *)
let forget_problems name = Hashtbl.remove problems name
