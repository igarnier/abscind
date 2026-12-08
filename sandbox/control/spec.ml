(* Sandbox specifications: what a client asks for in PUT /v1/sandboxes/KEY.

   Everything here is validated before any of it reaches a podman command
   line: names, label keys, sizes and the image reference are checked
   against conservative character sets, so that nothing can be taken for an
   option or break out of its argument. *)

type secret_mode = Env | File

(* A secret's value is given in the spec, or is one that control holds
   ([{"from": "control"}], see Credentials), for credentials the client
   should not hold. *)
type source = Value of string | From_control

type secret = { source : source; mode : secret_mode }

(* How a host talks to the agent: agentd's HTTP API (the web page), or
   relay mode, where the host is the ACP client, attached through the
   control plane (GET /v1/sandboxes/ID/attach). *)
type mode = Http | Relay

let mode_text = function Http -> "http" | Relay -> "relay"
let mode_of_text = function "http" -> Some Http | "relay" -> Some Relay | _ -> None

type t = {
  image : string option;  (** Default: the control plane's image. *)
  agent : string;  (** One of {!Agent.names}. *)
  mode : mode;  (** Default: [Http]. *)
  labels : (string * string) list;  (** The client's own, sorted by key. *)
  env : (string * string) list;  (** Sorted by name. *)
  secrets : (string * secret) list;  (** Sorted by name. *)
  memory : string;  (** Podman's syntax: digits and an optional unit. *)
  cpus : float option;
  pids : int;
  max_lifetime : int option;  (** Seconds. *)
  model : string option;
      (** The model the agent starts with (the agent resolves it; a session
          may change it). *)
  egress_require : bool;
      (** [egress.require: "allowlist"]: refuse to create the sandbox unless
          its egress would be "allowlist" (see Egress). *)
  egress_allow : Egress_policy.pattern list;
      (** Hosts the sandbox may reach through the egress proxy, besides its
          agent's own, as the proxy reads them; in the order of
          their text, without duplicates. Their text: {!egress_allow_text}. *)
}

(* --- Character sets -------------------------------------------------------- *)

let is_alnum = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true | _ -> false

(* Environment variable and secret names. *)
let valid_var name =
  name <> ""
  && (match name.[0] with 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false)
  && String.for_all (fun c -> is_alnum c || c = '_') name

(* Label keys: what Docker and Podman conventions use (reverse DNS,
   dashes, slashes), never starting with a dash. The [abscind.] prefix is
   ours. *)
let valid_label_key k =
  k <> ""
  && String.length k <= 128
  && is_alnum k.[0]
  && String.for_all (fun c -> is_alnum c || String.contains "._-/" c) k

let reserved_label k = String.starts_with ~prefix:"abscind." k

(* Values (labels, environment, keys): any printable text, no control
   characters, and valid UTF-8 (C7): a label comes back in records and
   events as a JSON string, which must be text (Yojson does not check what
   it parses, nor what it writes). *)
let printable s = String.is_valid_utf_8 s && String.for_all (fun c -> Char.code c >= 0x20 && c <> '\x7f') s

let valid_key k = k <> "" && String.length k <= 256 && printable k

(* Image references: name[:tag][@digest], or an image ID. *)
let valid_image s =
  s <> ""
  && String.length s <= 512
  && is_alnum s.[0]
  && String.for_all (fun c -> is_alnum c || String.contains "._-/:@" c) s

let valid_memory s =
  let n = String.length s in
  n > 0 && n <= 16
  && (match s.[n - 1] with
     | '0' .. '9' -> String.for_all (function '0' .. '9' -> true | _ -> false) s
     | 'b' | 'k' | 'm' | 'g' ->
         n > 1
         && String.for_all
              (function '0' .. '9' -> true | _ -> false)
              (String.sub s 0 (n - 1))
     | _ -> false)

(* ISO 8601 durations, the subset P[nD][T[nH][nM][nS]], in seconds. *)
let parse_duration s =
  let n = String.length s in
  if n < 3 || s.[0] <> 'P' then None
  else
    let rec go i in_time acc num seen =
      if i = n then if num = "" && seen then Some acc else None
      else
        match s.[i] with
        | '0' .. '9' as c when String.length num < 9 ->
            go (i + 1) in_time acc (num ^ String.make 1 c) seen
        | 'T' when (not in_time) && num = "" && i + 1 < n -> go (i + 1) true acc "" seen
        | unit when num <> "" -> (
            let v = int_of_string num in
            let mult =
              match (in_time, unit) with
              | false, 'D' -> Some 86400
              | true, 'H' -> Some 3600
              | true, 'M' -> Some 60
              | true, 'S' -> Some 1
              | _ -> None
            in
            match mult with
            | Some m -> go (i + 1) in_time (acc + (v * m)) "" true
            | None -> None)
        | _ -> None
    in
    go 1 false 0 "" false

(* The egress patterns' text, normalized: what the fingerprint, the label,
   the record and the proxy's policy hold. *)
let egress_allow_text t = List.map Egress_policy.pattern_to_string t.egress_allow

(* Variables control sets for the egress proxy, which a spec cannot. *)
let proxy_vars = [ "HTTPS_PROXY"; "https_proxy" ]

(* --- JSON ---------------------------------------------------------------------- *)

let ( let* ) = Result.bind

let fields_of what = function
  | `Assoc l -> Ok l
  | _ -> Error (what ^ " must be an object")

let check_known what known fields =
  match List.find_opt (fun (k, _) -> not (List.mem k known)) fields with
  | Some (k, _) -> Error (Printf.sprintf "%s: unknown field %S" what k)
  | None -> Ok ()

let no_duplicates what l =
  let keys = List.map fst l in
  if List.length (List.sort_uniq compare keys) = List.length keys then Ok ()
  else Error (what ^ ": duplicate names")

let string_map what ~valid_name ~name_error json =
  let* fields = fields_of what json in
  let* () = no_duplicates what fields in
  let* l =
    List.fold_left
      (fun acc (k, v) ->
        let* acc = acc in
        if not (valid_name k) then Error (Printf.sprintf "%s: %S %s" what k name_error)
        else
          match v with
          | `String s when printable s -> Ok ((k, s) :: acc)
          | `String _ -> Error (Printf.sprintf "%s.%s: control characters, or not UTF-8" what k)
          | _ -> Error (Printf.sprintf "%s.%s must be a string" what k))
      (Ok []) fields
  in
  Ok (List.sort compare l)

let parse_secret name json =
  let what = "secrets." ^ name in
  let* fields = fields_of what json in
  let* () = check_known what [ "value"; "from"; "as" ] fields in
  let* source =
    match (List.assoc_opt "value" fields, List.assoc_opt "from" fields) with
    | Some (`String s), None when s <> "" -> Ok (Value s)
    | None, Some (`String "control") -> Ok From_control
    | Some _, Some _ -> Error (what ^ ": either value or from, not both")
    | None, Some _ -> Error (what ^ ".from: only \"control\" is supported")
    | _ -> Error (what ^ ".value must be a non-empty string")
  in
  let* mode =
    match List.assoc_opt "as" fields with
    | None | Some (`String "env") -> Ok Env
    | Some (`String "file") -> Ok File
    | _ -> Error (what ^ ".as must be \"env\" or \"file\"")
  in
  Ok { source; mode }

let of_json json =
  let* fields = fields_of "the spec" json in
  let* () =
    match List.assoc_opt "volume" fields, List.assoc_opt "placement" fields with
    | Some _, _ -> Error "volume: not supported yet"
    | _, Some (`String "local") | _, None -> Ok ()
    | _, Some _ -> Error "placement: only \"local\" is supported yet"
  in
  let* () =
    check_known "the spec"
      [ "image"; "agent"; "mode"; "placement"; "labels"; "env"; "secrets"; "resources"; "maxLifetime"; "egress"; "model" ]
      fields
  in
  let get k = List.assoc_opt k fields in
  let* image =
    match get "image" with
    | None | Some `Null -> Ok None
    | Some (`String s) when valid_image s -> Ok (Some s)
    | Some _ -> Error "image: not an image reference"
  in
  let* agent =
    match get "agent" with
    | None -> Ok Agent.default.name
    | Some (`String a) when List.mem a Agent.names -> Ok a
    | Some _ -> Error ("agent must be one of: " ^ String.concat ", " Agent.names)
  in
  let* mode =
    let text = match get "mode" with None -> Some (mode_text Http) | Some (`String m) -> Some m | Some _ -> None in
    Option.to_result ~none:"mode must be \"http\" or \"relay\"" (Option.bind text mode_of_text)
  in
  let* labels =
    match get "labels" with
    | None -> Ok []
    | Some j ->
        let* l =
          string_map "labels" ~valid_name:valid_label_key
            ~name_error:"is not a valid label key" j
        in
        (match List.find_opt (fun (k, _) -> reserved_label k) l with
        | Some (k, _) -> Error (Printf.sprintf "labels: %S is reserved" k)
        | None -> Ok l)
  in
  let* env =
    match get "env" with
    | None -> Ok []
    | Some j -> string_map "env" ~valid_name:valid_var ~name_error:"is not a variable name" j
  in
  let* secrets =
    match get "secrets" with
    | None -> Ok []
    | Some j ->
        let* fields = fields_of "secrets" j in
        let* () = no_duplicates "secrets" fields in
        let* l =
          List.fold_left
            (fun acc (k, v) ->
              let* acc = acc in
              if not (valid_var k) then
                Error (Printf.sprintf "secrets: %S is not a variable name" k)
              else
                let* s = parse_secret k v in
                Ok ((k, s) :: acc))
            (Ok []) fields
        in
        Ok (List.sort compare l)
  in
  let* () =
    match List.find_opt (fun v -> List.mem_assoc v env || List.mem_assoc v secrets) proxy_vars with
    | Some v -> Error (v ^ " is set by the control plane (the egress proxy)")
    | None -> Ok ()
  in
  let* () =
    match List.find_opt (fun (k, (s : secret)) -> s.mode = Env && List.mem_assoc k env) secrets with
    | Some (k, _) -> Error (Printf.sprintf "%s is both in env and in secrets" k)
    | None -> Ok ()
  in
  let* memory, cpus, pids =
    match get "resources" with
    | None -> Ok ("4g", None, 1024)
    | Some j ->
        let* r = fields_of "resources" j in
        let* () = check_known "resources" [ "memory"; "cpus"; "pids" ] r in
        let* memory =
          match List.assoc_opt "memory" r with
          | None -> Ok "4g"
          | Some (`String m) when valid_memory m -> Ok m
          | Some _ -> Error "resources.memory: e.g. \"4g\", \"512m\""
        in
        let* cpus =
          match List.assoc_opt "cpus" r with
          | None -> Ok None
          | Some (`Int n) when n > 0 && n <= 256 -> Ok (Some (float_of_int n))
          | Some (`Float f) when f > 0. && f <= 256. -> Ok (Some f)
          | Some _ -> Error "resources.cpus: a positive number"
        in
        let* pids =
          match List.assoc_opt "pids" r with
          | None -> Ok 1024
          | Some (`Int n) when n >= 16 && n <= 1_000_000 -> Ok n
          | Some _ -> Error "resources.pids: an integer from 16"
        in
        Ok (memory, cpus, pids)
  in
  let* max_lifetime =
    match get "maxLifetime" with
    | None | Some `Null -> Ok None
    | Some (`String d) -> (
        match parse_duration d with
        | Some s when s > 0 -> Ok (Some s)
        | _ -> Error "maxLifetime: an ISO 8601 duration such as \"PT24H\"")
    | Some _ -> Error "maxLifetime must be a string"
  in
  (* A model name as the agent's command line takes it: never a flag, no
     space or control character; UTF-8, since it is shown back (C7). *)
  let* model =
    match get "model" with
    | None | Some `Null -> Ok None
    | Some (`String m)
      when m <> "" && m.[0] <> '-' && String.length m <= 200 && String.is_valid_utf_8 m
           && String.for_all (fun c -> c > ' ' && c <> '\127') m ->
        Ok (Some m)
    | Some _ -> Error "model: a model name (no spaces, not starting with -, at most 200 characters)"
  in
  let* egress_require =
    match get "egress" with
    | Some (`Assoc e) -> (
        match List.assoc_opt "require" e with
        | None | Some `Null -> Ok false
        | Some (`String "allowlist") -> Ok true
        | Some _ -> Error "egress.require: \"allowlist\" (the only value it takes)")
    | _ -> Ok false
  in
  let* egress_allow =
    match get "egress" with
    | None | Some `Null -> Ok []
    | Some j -> (
        let* e = fields_of "egress" j in
        let* () = check_known "egress" [ "allow"; "require" ] e in
        match List.assoc_opt "allow" e with
        | None -> Ok []
        | Some (`List l) when List.length l <= 256 ->
            let* l =
              List.fold_left
                (fun acc h ->
                  let* acc = acc in
                  match h with
                  | `String h -> (
                      (* The proxy's own rules (shared with it), so that a
                         list control accepts is one the proxy reads. *)
                      match Egress_policy.pattern_of_string h with
                      | Ok p -> Ok (p :: acc)
                      | Error _ ->
                          Error
                            (Printf.sprintf
                               "egress.allow: %S is not host[:port] or *.domain[:port] (names only)" h))
                  | _ -> Error "egress.allow: strings only")
                (Ok []) l
            in
            (* By their text: the fingerprint depends on the order. *)
            let text = Egress_policy.pattern_to_string in
            Ok (List.sort_uniq (fun a b -> compare (text a) (text b)) l)
        | Some _ -> Error "egress.allow: a list of at most 256 hosts")
  in
  Ok { image; agent; mode; labels; env; secrets; memory; cpus; pids; max_lifetime; model; egress_require; egress_allow }

(* --- Identity ------------------------------------------------------------------ *)

let hex_digest s = Digest.BLAKE256.to_hex (Digest.BLAKE256.string s)

(* A sandbox's name: its container's, and the prefix of everything it owns
   (secrets, network, volumes, its directory in control's state). Podman
   names cannot hold every character a key may (e.g. "/"), and a
   fixed-length hash keeps names unambiguous.

   [Name.t] is a string that is one: control's functions take it, so that a
   name from a request, or from Podman, reaches them only checked. [of_key]
   and [of_string] must change together (a test checks that the first's names
   pass the second): exactly "abscind-" and 16 lowercase hex digits, so that no other object's name (the proxy's
   "abscind-proxy-...", a sandbox's "...-secret-...") is one, and a name's
   prefix "NAME-" matches only its own objects. *)
module Name : sig
  type t = private string

  val of_key : string -> t
  val of_string : string -> t option
end = struct
  type t = string

  let prefix = "abscind-"
  let of_key key = prefix ^ String.sub (hex_digest ("key\000" ^ key)) 0 16
  let hex = function '0' .. '9' | 'a' .. 'f' -> true | _ -> false

  (* Each character checked, no regular expression: Str's [$] matches
     before a final newline. *)
  let of_string s =
    if
      String.length s = String.length prefix + 16
      && String.starts_with ~prefix s
      && String.for_all hex (String.sub s (String.length prefix) 16)
    then Some s
    else None
end

let is_sandbox_name s = Option.is_some (Name.of_string s)

(* A fingerprint of the spec as sent, except secret values, so that a
   repeated PUT can be told apart from a conflicting one without the
   secrets ending up in a label. An absent image stays absent: a change of
   the control plane's default image is not a change of the request. *)
let fingerprint t =
  let assoc l = `Assoc (List.map (fun (k, v) -> (k, `String v)) l) in
  let canonical =
    `Assoc
      [
        ("image", match t.image with Some i -> `String i | None -> `Null);
        ("agent", `String t.agent);
        ("labels", assoc t.labels);
        ("env", assoc t.env);
        ( "secrets",
          assoc
            (List.map
               (fun (k, (s : secret)) ->
                 ( k,
                   (match s.mode with Env -> "env" | File -> "file")
                   ^ match s.source with Value _ -> "" | From_control -> ",control" ))
               t.secrets) );
        ("memory", `String t.memory);
        ("cpus", match t.cpus with Some c -> `Float c | None -> `Null);
        ("pids", `Int t.pids);
        ("maxLifetime", match t.max_lifetime with Some s -> `Int s | None -> `Null);
      ]
  in
  (* [mode] counts only when it is not the default, so that sandboxes made
     before it existed keep their fingerprints. Its text here is a constant,
     not [mode_text]: it must stay what it is if the API's ever changes. *)
  let canonical =
    match (t.mode, canonical) with
    | Relay, `Assoc l -> `Assoc (l @ [ ("mode", `String "relay") ])
    | _ -> canonical
  in
  (* Likewise the egress list, when not empty. *)
  let canonical =
    match (egress_allow_text t, canonical) with
    | [], _ -> canonical
    | l, `Assoc f -> `Assoc (f @ [ ("egressAllow", `List (List.map (fun h -> `String h) l)) ])
    | _ -> canonical
  in
  (* And the model, when there is one. *)
  let canonical =
    match (t.model, canonical) with
    | Some m, `Assoc f -> `Assoc (f @ [ ("model", `String m) ])
    | _ -> canonical
  in
  (* And the requirement, when there is one. *)
  let canonical =
    match canonical with
    | `Assoc f when t.egress_require -> `Assoc (f @ [ ("egressRequire", `String "allowlist") ])
    | _ -> canonical
  in
  String.sub (hex_digest (Yojson.Safe.to_string canonical)) 0 32
