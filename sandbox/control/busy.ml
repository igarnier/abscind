(* Whether a sandbox's agent is busy. *)

open Helpers
open Context
open Podman
open Sandbox

(* --- Whether the agent is busy (pt6w50dr) -----------------------------------

   GET /v1/sandboxes/ID/busy: [busy] and [activity], read live from agentd's
   status answer: its turn, its running ACP terminals, and its foreign
   processes (agent/libs/busy). One read, under one bound, no lock. *)

type activity = {
  turn : bool;
  relay : (string * Yojson.Safe.t list * int) option;
      (** The channel, the unanswered prompts' ids and the last seq, of one
          moment (wsc4z3wx); all or none: an image from before does not say. *)
  terminals : int;
  processes : int;
}

(* Exited: nothing runs. Unknown: cannot tell (paused, http mode,
   creating, deleting, or a read that failed, timed out or did not
   settle), never "no turn". *)
type busy_read = Busy_exited | Busy_unknown | Busy_known of activity

let busy_bound = 5.0

let read_busy (ctx : _ ctx) (s : sandbox) =
  if s.state = Exited then Busy_exited
  else if s.state <> Running || s.mode <> Relay then Busy_unknown
  else
    match read_token ctx s.name with
    | Error _ -> Busy_unknown
    | Ok token -> (
        let line = Yojson.Safe.to_string (`Assoc [ ("status", `Assoc [ ("token", `String token) ]) ]) ^ "\n" in
        let deadline = Eio.Time.now ctx.clock +. busy_bound in
        let read () =
          Result.map_error
            (fun e -> `Failed e)
            (podman ctx ~stdin:line
               [ "exec"; "-i"; (s.name :> string); "timeout"; "-s"; "KILL"; Printf.sprintf "%.0f" busy_bound; "agentd"; "attach" ])
        in
        let unknown why =
          Logs.info (fun m -> m "%s: busy: cannot tell (%s)" (s.name :> string) (Log_text.shown ~max:300 why));
          Busy_unknown
        in
        match by ctx ~deadline read with
        | Error `Timeout -> unknown (Printf.sprintf "no answer within %g s" busy_bound)
        | Error (`Failed e) -> unknown e
        | Ok out -> (
            match member "status" (Yojson.Safe.from_string (String.trim out)) with
            | exception Yojson.Json_error _ -> unknown ("agentd's answer: " ^ out)
            | None -> unknown ("agentd's answer: " ^ out)
            | Some st -> (
                match (member "turnInProgress" st, member "terminals" st, member "settled" st, member "processes" st) with
                | Some (`Bool turn), Some (`Int terminals), Some (`Bool true), Some (`Int processes) ->
                    let relay =
                      match (member "channel" st, member "prompts" st, member "lastSeq" st) with
                      | Some (`String channel), Some (`List prompts), Some (`Int last_seq) -> Some (channel, prompts, last_seq)
                      | _ -> None
                    in
                    Busy_known { turn; relay; terminals; processes }
                | _, _, Some (`Bool false), _ -> unknown "agentd's scan of /proc did not settle"
                | _ -> unknown ("agentd's answer (an image from before busy?): " ^ out))))

(* The record's two fields, from one read: [busy] is true exactly when a
   part is, so the two cannot disagree. *)
let busy_fields = function
  | Busy_exited -> [ ("busy", `Bool false); ("activity", `Null) ]
  | Busy_unknown -> [ ("busy", `Null); ("activity", `Null) ]
  | Busy_known a ->
      let channel, prompts, last_seq =
        match a.relay with
        | Some (channel, prompts, last_seq) -> (`String channel, `List prompts, `Int last_seq)
        | None -> (`Null, `Null, `Null)
      in
      [
        ("busy", `Bool (a.turn || a.terminals > 0 || a.processes > 0));
        ( "activity",
          `Assoc
            [
              ("turnInProgress", `Bool a.turn); ("prompts", prompts); ("channel", channel); ("lastSeq", last_seq);
              ("terminals", `Int a.terminals); ("processes", `Int a.processes);
            ] );
      ]
