(* Asking an agent's API for its models, with control's credential
   (ja0m2z73): what Models_cache is given. *)

open Credentials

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
  | Some { url; headers; format; unlisted = _ }, Some credential ->
      let rec pages after acc n =
        if n = 0 then Error "more than 10 pages"
        else
          let uri =
            match format with
            | `Vibe_catalog -> Uri.of_string url
            | `Pages ->
                Uri.add_query_params' (Uri.of_string url)
                  (("limit", "1000") :: (match after with Some a -> [ ("after_id", a) ] | None -> []))
          in
          let parse json =
            match format with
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
