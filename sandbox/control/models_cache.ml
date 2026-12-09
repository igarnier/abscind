(* The models each agent's API lists. *)

open Credentials

(* --- Models (ja0m2z73) ----------------------------------------------------

   What each agent's API lists, asked by control (on the host) with the
   credential in its own environment, refreshed hourly in the background;
   GET /v1/info offers the agent's aliases first, then those. Kept in
   memory: a restart asks again. *)

let models_cache : (string, Models.model list) Hashtbl.t = Hashtbl.create 2
let models_fetched : (string, float) Hashtbl.t = Hashtbl.create 2

(* After a success, an hour; after a failure, five minutes. *)
let models_refresh = 3600.
let models_retry = 300.

(* A client for HTTPS, verifying hosts against the system's CAs. *)
let https_client net =
  match Ca_certs.authenticator () with
  | Error (`Msg e) -> Error ("the system's CAs: " ^ e)
  | Ok authenticator -> (
      Lazy.force Ca.rng;
      match Tls.Config.client ~authenticator () with
      | Error (`Msg e) -> Error e
      | Ok config ->
          let https uri raw =
            let host =
              Option.bind (Uri.host uri) (fun h -> Result.to_option (Result.bind (Domain_name.of_string h) Domain_name.host))
            in
            Tls_eio.client_of_flow config ?host raw
          in
          Ok (Cohttp_eio.Client.make ~https:(Some https) net))

(* The agent's credential in control's environment, as the header its API
   takes. *)
let api_credential (agent : Agent.t) =
  List.find_map
    (fun (c : Agent.credential) ->
      match credential c.var with
      | Some v when v <> "" && not (String.exists (fun ch -> ch < ' ' || ch = '\127') v) ->
          Some (match c.inject with `Bearer -> ("authorization", "Bearer " ^ v) | `Header h -> (String.lowercase_ascii h, v))
      | _ -> None)
    agent.credentials

(* All pages of the agent's model list. Errors never quote the request
   (its headers hold the credential). *)
let fetch_models ~client ~clock (agent : Agent.t) =
  match (agent.models_api, api_credential agent) with
  | None, _ -> Error "no model API"
  | _, None -> Error "no credential in control's environment"
  | Some (url, headers), Some credential ->
      let rec pages after acc n =
        if n = 0 then Error "more than 10 pages"
        else
          let uri =
            match agent.models_format with
            | `Vibe_catalog -> Uri.of_string url
            | `Pages ->
                Uri.add_query_params' (Uri.of_string url)
                  (("limit", "1000") :: (match after with Some a -> [ ("after_id", a) ] | None -> []))
          in
          let parse json =
            match agent.models_format with
            | `Pages -> Models.page_of_json json
            | `Vibe_catalog -> Result.map (fun l -> (l, None)) (Models.catalog_of_json json)
          in
          match
            Eio.Time.with_timeout_exn clock 15. (fun () ->
                Eio.Switch.run @@ fun sw ->
                let response, body =
                  Cohttp_eio.Client.call client ~sw ~headers:(Http.Header.of_list (credential :: headers)) `GET uri
                in
                (Http.Response.status response, Eio.Buf_read.(of_flow ~max_size:(4 * 1024 * 1024) body |> take_all)))
          with
          | exception Eio.Time.Timeout -> Error "no answer within 15 s"
          | exception (Eio.Cancel.Cancelled _ as e) -> raise e
          (* Anything else (TLS, HTTP parsing, I/O) is this fetch's failure,
             never control's: this runs in a daemon of control's switch. *)
          | exception _ -> Error "the connection failed"
          | `OK, text -> (
              match parse (Yojson.Safe.from_string text) with
              | exception Yojson.Json_error _ -> Error "not JSON"
              | Error e -> Error e
              | Ok (models, None) -> Ok (acc @ models)
              | Ok (models, Some next) -> pages (Some next) (acc @ models) (n - 1))
          | status, _ -> Error ("HTTP " ^ Http.Status.to_string status)
      in
      pages None [] 10

(* Refreshes the lists that are due. *)
let refresh_models ~client ~clock =
  let now = Unix.gettimeofday () in
  List.iter
    (fun (agent : Agent.t) ->
      let due =
        match Hashtbl.find_opt models_fetched agent.name with
        | None -> true
        | Some t -> now -. t > if Hashtbl.mem models_cache agent.name then models_refresh else models_retry
      in
      if agent.models_api <> None && due then (
        Hashtbl.replace models_fetched agent.name now;
        match fetch_models ~client ~clock agent with
        | Ok models ->
            Hashtbl.replace models_cache agent.name models;
            Logs.info (fun m -> m "models: %s's API lists %d" agent.name (List.length models))
        | Error e ->
            Logs.warn (fun m ->
                m "models: %s's API: %s (%s)" agent.name e
                  (if Hashtbl.mem models_cache agent.name then "keeping the last list" else "offering its aliases"))))
    Agent.all

(* The models to offer for an agent: its aliases, then its API's list
   when control has one; [None] when it has neither. *)
let models_for (a : Agent.t) =
  match Hashtbl.find_opt models_cache a.name with
  | Some l -> Some (Models.merge ~aliases:a.aliases l, "api")
  | None when a.aliases <> [] -> Some (Models.merge ~aliases:a.aliases [], "aliases")
  | None -> None

(* GET /v1/info's [agents]. *)
let agents_json ~image =
  `List
    (List.map
       (fun (a : Agent.t) ->
         let models, source =
           match models_for a with
           | Some (l, source) -> (`List (List.map Models.to_json l), `String source)
           | None -> (`Null, `Null)
         in
         let vars cs = `List (List.map (fun (c : Agent.credential) -> `String c.var) cs) in
         `Assoc
           ([
             ("name", `String a.name);
             ("credentials", vars a.credentials);
             ( "injectable",
               vars (if Agent.injectable a then List.filter (fun (c : Agent.credential) -> c.placeholder <> None) a.credentials else []) );
             ("modelHosts", `List (List.map (fun h -> `String h) a.model_hosts));
             ("models", models);
             ("defaultModel", match a.default_model with Some m -> `String m | None -> `Null);
             ("modelsSource", source);
           ]
           @ image a))
       Agent.all)
