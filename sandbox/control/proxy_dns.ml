let address s =
  match Unix.inet_addr_of_string s with
  | a -> Ok (Unix.string_of_inet_addr a)
  | exception Failure _ -> Error (Printf.sprintf "%S is not an IP address" s)

let rec addresses = function
  | [] -> Ok []
  | `String s :: rest -> Result.bind (address s) (fun a -> Result.map (fun l -> a :: l) (addresses rest))
  | _ -> Error "an address that is not a string"

let parse text = match Yojson.Safe.from_string text with j -> Ok j | exception Yojson.Json_error e -> Error e

let forwarders text =
  match parse text with
  | Error e -> Error e
  | Ok (`Assoc l) -> (
      match List.assoc_opt "DnsForwardIps" l with
      | Some (`List (_ :: _ as ips)) -> addresses ips
      | _ -> Error "no DnsForwardIps")
  | Ok _ -> Error "not an object"

let servers text =
  match parse text with
  | Error e -> Error e
  | Ok (`List [ `Assoc l ]) -> (
      match List.assoc_opt "network_dns_servers" l with
      | None | Some `Null -> Ok []
      | Some (`List ips) -> addresses ips
      | Some _ -> Error "network_dns_servers is not a list")
  | Ok _ -> Error "not one network"

type outcome = Unchanged | Set of { now : string list; before : string list } | Not_set of string

let ensure ~forwarders ~servers ~update =
  match forwarders () with
  | Error e -> Not_set ("Podman's DNS forwarder: " ^ e)
  | Ok want -> (
      match servers () with
      | Error e -> Not_set ("the network's DNS servers: " ^ e)
      | Ok have -> (
          let without l = List.filter (fun a -> not (List.mem a l)) in
          let flag f = List.concat_map (fun a -> [ f; a ]) in
          match flag "--dns-add" (without have want) @ flag "--dns-drop" (without want have) with
          | [] -> Unchanged
          | args -> (
              match update args with
              | Ok () -> Set { now = want; before = have }
              | Error e -> Not_set ("podman network update: " ^ e))))

type lookup = Resolves | Fails | Unknown of string

(* Its status is printed, not returned: podman exec's own failures have
   statuses too. *)
let lookup_command host =
  [ "sh"; "-c"; "timeout 5 getent ahosts \"$1\" > /dev/null 2>&1; echo \"getent: $?\""; "sh"; host ]

let lookup_of = function
  | Error e -> Unknown e
  | Ok out -> (
      match String.trim out with
      | "getent: 0" -> Resolves
      (* getent's "not found", a server's failure included; timeout's. *)
      | "getent: 2" | "getent: 124" -> Fails
      | other -> Unknown other)

type state = { failures : int; confirm : bool }

let initial = { failures = 0; confirm = false }

type action = Nothing | Report of { first : bool } | Clear of { reported : bool }

let step { failures = n; _ } = function
  | Resolves -> (initial, Clear { reported = n >= 2 })
  | Fails -> ({ failures = n + 1; confirm = n = 0 }, if n = 0 then Nothing else Report { first = n = 1 })
  | Unknown _ -> ({ failures = n; confirm = false }, Nothing)

let confirm_soon s = s.confirm
