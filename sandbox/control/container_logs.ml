(* How containers log. *)

open Podman
open Problems
open Sandbox

(* Containers' logs (S6): every container control runs (sandboxes and the
   proxy) logs with the k8s-file driver, at most [log_max_size] each,
   whatever the host's default driver: the agent writes its adapter's
   stderr and provokes the proxy's refusal lines. Each log is then a file
   of its own, outside the user's journal, read through [podman logs] as
   before; past the size, conmon truncates it and the oldest lines go.
   journald, the default on many hosts, would ignore the size, and put the
   lines in the user's journal under control's own unit: one size limit
   and one rate budget for control, the proxy and every sandbox, so that a
   flooding agent could push control's own record out (Ilias chose k8s-file
   on 2kqakabr). What a truncation can lose: a problem line of the proxy's
   that control's follower was about to read (problems are reports, and
   recur); not agentd's readiness line, read from the start, long before
   16 MiB; GET .../logs gives what is left. *)
let log_driver = "k8s-file"
let log_max_size = "16mb"
let log_args = [ "--log-driver"; log_driver; "--log-opt"; "max-size=" ^ log_max_size ]

(* Sandboxes created before control forced [log_driver] (S6) keep the
   driver they were made with, journald on many hosts: their logs are not
   bounded, and share the user's journal with control's own. Said at
   start, once, in one warning naming them and a problem on each, which
   goes when the sandbox is deleted (recreating it bounds its log). *)
let old_log_drivers ctx =
  match list_sandboxes ctx with
  | Error e -> Logs.warn (fun m -> m "containers' logs: could not list the sandboxes: %s" e)
  | Ok l -> (
      let old =
        List.filter_map
          (fun s ->
            match podman ctx [ "inspect"; "--format"; "{{.HostConfig.LogConfig.Type}}"; (s.name :> string) ] with
            | Ok d when String.trim d <> log_driver -> Some (s.name, String.trim d)
            | _ -> None)
          l
      in
      List.iter
        (fun (name, driver) ->
          raise_problem name ~kind:"log-unbounded" ~key:"log-unbounded"
            ~detail:[ ("driver", `String driver) ]
            (Printf.sprintf
               "this sandbox was created with Podman's %s log driver, before control used %s with a size: its log \
                is not bounded%s. Recreate it to bound it (DELETE …?keepVolume=1, then PUT, keeps its workspace)."
               driver log_driver
               (if driver = "journald" then " (journald ignores the size), and shares the user's journal with control's log"
                else "")))
        old;
      match old with
      | [] -> ()
      | _ ->
          Logs.warn (fun m ->
              m "containers' logs: %d sandbox(es) created before %s was used, their logs unbounded until recreated: %s"
                (List.length old) log_driver
                (String.concat ", " (List.map (fun ((n : Spec.Name.t), d) -> (n :> string) ^ " (" ^ d ^ ")") old))))
