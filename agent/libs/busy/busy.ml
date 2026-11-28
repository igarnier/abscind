(* Which processes in a sandbox are the agent's work (pt6w50dr). See
   busy.mli. *)

type proc = { pid : int; ppid : int; zombie : bool; name : string }
type entry = Read of proc | Unreadable of int

let pid_of = function Read p -> p.pid | Unreadable pid -> pid

type cls = Excluded | Not_running | Resident | Foreign
type roles = { self : int; clients : int list; adapter : int option; helpers : string list }

let find scan pid = List.find_map (function Read p when p.pid = pid -> Some p | _ -> None) scan

(* [pid] and its ancestors among [scan], stopping at 0, at a parent not
   read, or after as many steps as there are entries (a loop in a scan
   taken while pids were reused). *)
let chain scan pid =
  let rec go acc pid n =
    if pid <= 0 || n < 0 then acc
    else
      match find scan pid with
      | None -> pid :: acc
      | Some p -> go (pid :: acc) p.ppid (n - 1)
  in
  go [] pid (List.length scan)

(* The excluded chains once per scan: [class_of roles scan] is the
   classifier for that scan. *)
let class_of roles scan =
  let excluded =
    1 :: (chain scan roles.self @ List.concat_map (chain scan) roles.clients)
  in
  (* Resident: the adapter, or a helper whose parent is resident; the
     depth bound as in [chain]. *)
  let rec resident (p : proc) n =
    Some p.pid = roles.adapter
    || n > 0
       && (not p.zombie)
       && List.mem p.name roles.helpers
       && match find scan p.ppid with Some parent -> resident parent (n - 1) | None -> false
  in
  function
  | Unreadable pid when List.mem pid excluded -> Excluded
  | Unreadable _ -> Foreign
  | Read p when List.mem p.pid excluded -> Excluded
  | Read p when p.zombie -> Not_running
  | Read p when resident p (List.length scan) -> Resident
  | Read _ -> Foreign

type verdict = Settled of entry list | Unsettled

let scan ?(attempts = 3) roles ~list ~read =
  let rec go n =
    let first = list () in
    let entries = List.map read first in
    let second = list () in
    if List.for_all (fun pid -> List.mem pid first) second then
      let cls = class_of roles entries in
      Settled (List.filter (fun e -> cls e = Foreign) entries)
    else if n <= 1 then Unsettled
    else go (n - 1)
  in
  go attempts

let name_of_cmdline ~cmdline ~comm =
  match String.split_on_char '\000' cmdline with
  | argv0 :: _ when argv0 <> "" -> Filename.basename argv0
  | _ -> comm

let parse_stat text =
  match (String.index_opt text '(', String.rindex_opt text ')') with
  | Some a, Some b when b > a -> (
      let comm = String.sub text (a + 1) (b - a - 1) in
      let rest = String.sub text (b + 1) (String.length text - b - 1) in
      match List.filter (( <> ) "") (String.split_on_char ' ' (String.trim rest)) with
      | state :: ppid :: _ when String.length state = 1 -> (
          match int_of_string_opt ppid with Some ppid -> Some (ppid, state.[0], comm) | None -> None)
      | _ -> None)
  | _ -> None
