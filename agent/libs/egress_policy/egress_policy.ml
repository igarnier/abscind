(* The egress proxy's policy: what control writes (state/egress/policy.json)
   and the proxy reads, in one place for both (Q3). Its types, the host
   patterns of a sandbox's allow list, and the JSON codec. *)

type host_pattern = Exact of string | Subdomains_of of string
type pattern = { host : host_pattern; port : int }
type sandbox = {
  name : string;
  token : string;
  allow : pattern list;
  terminate : string list;
  credential : (string * string) option;
}
type policy = { sandboxes : sandbox list; deny_addresses : Eio.Net.Ipaddr.v4v6 list }

(* A DNS name, lowercased, without a final dot: labels of letters, digits
   and hyphens (underscores too, seen in the wild), at least one dot, and a
   last label that is neither all digits nor hexadecimal ("0x7f.1"): no
   real TLD is, and getaddrinfo would read such names as IPv4 addresses. *)
let normalize_name s =
  let s = String.lowercase_ascii s in
  let s =
    if String.length s > 0 && s.[String.length s - 1] = '.' then String.sub s 0 (String.length s - 1)
    else s
  in
  let label_ok l =
    l <> "" && String.length l <= 63
    && String.for_all (function 'a' .. 'z' | '0' .. '9' | '-' | '_' -> true | _ -> false) l
    && l.[0] <> '-'
    && l.[String.length l - 1] <> '-'
  in
  let labels = String.split_on_char '.' s in
  if String.length s > 253 || List.length labels < 2 || not (List.for_all label_ok labels) then None
  else
    let last = List.nth labels (List.length labels - 1) in
    if String.for_all (function '0' .. '9' -> true | _ -> false) last || String.starts_with ~prefix:"0x" last then None
    else Some s

let split_port s =
  match String.rindex_opt s ':' with
  | None -> Ok (s, None)
  | Some i -> (
      let p = String.sub s (i + 1) (String.length s - i - 1) in
      (* At most 5 characters: the rule control's Spec had, kept when the
         two were made one (Q3); "000443" was the proxy's only difference. *)
      match int_of_string_opt p with
      | Some n
        when n >= 1 && n <= 65535 && String.length p <= 5
             && String.for_all (function '0' .. '9' -> true | _ -> false) p ->
          Ok (String.sub s 0 i, Some n)
      | _ -> Error ("bad port in " ^ s))

let pattern_of_string s =
  match split_port s with
  | Error e -> Error e
  | Ok (h, port) -> (
      let port = Option.value port ~default:443 in
      let wild, h =
        if String.starts_with ~prefix:"*." h then (true, String.sub h 2 (String.length h - 2))
        else (false, h)
      in
      match normalize_name h with
      | None -> Error ("not a host name: " ^ s)
      | Some h -> Ok { host = (if wild then Subdomains_of h else Exact h); port })

let pattern_to_string { host; port } =
  let h = match host with Exact h -> h | Subdomains_of d -> "*." ^ d in
  if port = 443 then h else Printf.sprintf "%s:%d" h port

let pattern_port { port; _ } = port

let matches { host; port } h p =
  p = port
  &&
  match host with
  | Exact e -> e = h
  | Subdomains_of d -> String.ends_with ~suffix:("." ^ d) h

let sandbox_of_json =
  let ( let* ) = Result.bind in
  let all f l =
    List.fold_right
      (fun x acc ->
        let* acc = acc in
        let* y = f x in
        Ok (y :: acc))
      l (Ok [])
  in
  let sandbox = function
    | `Assoc fields -> (
        match (List.assoc_opt "name" fields, List.assoc_opt "token" fields, List.assoc_opt "allow" fields) with
        | Some (`String name), Some (`String token), Some (`List allow) when name <> "" && token <> "" ->
            let* allow =
              all (function `String s -> pattern_of_string s | _ -> Error "allow: strings only") allow
            in
            let* terminate =
              match List.assoc_opt "terminate" fields with
              | None -> Ok []
              | Some (`List l) ->
                  all
                    (function
                      | `String s -> (
                          match normalize_name s with Some h -> Ok h | None -> Error ("terminate: not a host name: " ^ s))
                      | _ -> Error "terminate: strings only")
                    l
              | Some _ -> Error "terminate: a list"
            in
            (* Never quoted in an error: it is a secret. *)
            let* credential =
              match List.assoc_opt "credential" fields with
              | None -> Ok None
              | Some (`Assoc c) -> (
                  match (List.assoc_opt "header" c, List.assoc_opt "value" c) with
                  | Some (`String h), Some (`String v)
                    when h <> ""
                         && String.for_all (function 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false) h
                         && v <> ""
                         && not (String.exists (fun c -> Char.code c < 0x20 || Char.code c = 0x7f) v) ->
                      Ok (Some (h, v))
                  | _ -> Error "credential: a lowercase header name and a value without control characters")
              | Some _ -> Error "credential: an object"
            in
            Ok { name; token; allow; terminate; credential }
        | _ -> Error "a sandbox needs a name, a token and an allow list")
    | _ -> Error "a sandbox is an object"
  in
  sandbox

(* The format written (policy_to_json) and the newest one read: "version"
   at the top and, optionally, in a sandbox's entry. A reader meeting a
   newer top version reads what it knows and says so; an entry of a newer
   version is dropped (its sandbox then denied everything), so that a field
   a newer control adds to restrict a sandbox is never ignored by an older
   proxy. *)
let format_version = 1

type dropped = { entry : string option; reason : string }
type read = { policy : policy; dropped : dropped list; version : int }

let all f l =
  let ( let* ) = Result.bind in
  List.fold_right
    (fun x acc ->
      let* acc = acc in
      let* y = f x in
      Ok (y :: acc))
    l (Ok [])

let address = function
  | `String a -> (
      match Unix.inet_addr_of_string a with
      | ip -> Ok (Eio_unix.Net.Ipaddr.of_unix ip)
      | exception Failure _ -> Error ("not an IP address: " ^ a))
  | _ -> Error "denyAddresses: strings only"

let version_of fields =
  match List.assoc_opt "version" fields with
  | None -> Ok 1
  | Some (`Int n) when n >= 1 -> Ok n
  | Some _ -> Error "version: a positive integer"

(* Per sandbox: an entry that cannot be read, or of a newer version, is
   dropped with its reason, and the rest applies; so are all the entries of
   a name given twice. Not per sandbox: the top (an object with a sandboxes
   list, a version) and denyAddresses, whose entries are not safe to drop
   (an address meant to be refused would be allowed): any of those wrong,
   an Error, and the reader keeps its previous policy. Unknown fields are
   ignored. *)
let read_policy json =
  let ( let* ) = Result.bind in
  match json with
  | `Assoc fields -> (
      match (List.assoc_opt "sandboxes" fields, List.assoc_opt "denyAddresses" fields) with
      | Some (`List l), deny ->
          let* version = version_of fields in
          let* deny_addresses =
            match deny with
            | None -> Ok []
            | Some (`List l) -> all address l
            | Some _ -> Error "denyAddresses: a list"
          in
          let name_of = function
            | `Assoc f -> ( match List.assoc_opt "name" f with Some (`String n) when n <> "" -> Some n | _ -> None)
            | _ -> None
          in
          let entries =
            List.map
              (fun e ->
                let entry_version = match e with `Assoc f -> version_of f | _ -> Ok 1 in
                match entry_version with
                | Error r -> Error { entry = name_of e; reason = r }
                | Ok v when v > format_version ->
                    Error { entry = name_of e; reason = Printf.sprintf "a newer format (version %d)" v }
                | Ok _ -> (
                    match sandbox_of_json e with Ok s -> Ok s | Error r -> Error { entry = name_of e; reason = r }))
              l
          in
          let read = List.filter_map (function Ok s -> Some s | Error _ -> None) entries in
          let dropped = List.filter_map (function Error d -> Some d | Ok _ -> None) entries in
          let twice n = List.length (List.filter (fun (s : sandbox) -> s.name = n) read) > 1 in
          let sandboxes = List.filter (fun (s : sandbox) -> not (twice s.name)) read in
          let dropped =
            dropped
            @ List.map
                (fun n -> { entry = Some n; reason = "the same name twice" })
                (List.sort_uniq compare (List.filter_map (fun (s : sandbox) -> if twice s.name then Some s.name else None) read))
          in
          Ok { policy = { sandboxes; deny_addresses }; dropped; version }
      | _ -> Error "no sandboxes list")
  | _ -> Error "the policy is an object"

(* All or nothing: control's check of what it writes, and the tests. *)
let policy_of_json json =
  match read_policy json with
  | Error _ as e -> e
  | Ok { dropped = d :: _; _ } -> Error d.reason
  | Ok { version; _ } when version > format_version -> Error (Printf.sprintf "a newer format (version %d)" version)
  | Ok { policy; _ } -> Ok policy

let policy_to_json policy =
  `Assoc
    [
      ("version", `Int format_version);
      ( "denyAddresses",
        `List
          (List.map
             (fun ip -> `String (Format.asprintf "%a" Eio.Net.Ipaddr.pp ip))
             policy.deny_addresses) );
      ( "sandboxes",
        `List
          (List.map
             (fun s ->
               `Assoc
                 ([
                    ("name", `String s.name);
                    ("token", `String s.token);
                    ("allow", `List (List.map (fun p -> `String (pattern_to_string p)) s.allow));
                    ("terminate", `List (List.map (fun h -> `String h) s.terminate));
                  ]
                 @
                 match s.credential with
                 | None -> []
                 | Some (h, v) -> [ ("credential", `Assoc [ ("header", `String h); ("value", `String v) ]) ]))
             policy.sandboxes) );
    ]

