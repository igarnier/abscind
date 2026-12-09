(* The models each agent's API lists. *)

(* --- Models (ja0m2z73) ----------------------------------------------------

   What each agent's API lists, asked by control (on the host) with the
   credential in its own environment (Models_fetch), refreshed hourly in the
   background; GET /v1/info offers the agent's aliases first, then those.
   Kept in memory: a restart asks again.

   One fetch at a time per agent (f2n0myx4): the background refresh and a
   creation that meets a model not in the list go through [fetch_now], which
   joins the fetch in flight if there is one. That fetch runs in a fiber of
   control's switch, not of whoever asked: a request that goes away while
   waiting leaves it to finish, and the next asker finds its result. *)

type t = {
  sw : Eio.Switch.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  fetch : Agent.t -> (Models.model list, string) result;
  lists : (string, Models.model list) Hashtbl.t;  (* By agent: the last list got. *)
  started : (string, float) Hashtbl.t;  (* By agent: when its last fetch started. *)
  in_flight : (string, unit Eio.Promise.t) Hashtbl.t;  (* By agent: its fetch, until it ends. *)
}

let make ~sw ~clock ~fetch =
  {
    sw;
    clock = (clock :> float Eio.Time.clock_ty Eio.Resource.t);
    fetch;
    lists = Hashtbl.create 2;
    started = Hashtbl.create 2;
    in_flight = Hashtbl.create 2;
  }

(* After a success, an hour; after a failure, five minutes. *)
let models_refresh = 3600.
let models_retry = 300.

(* A creation's fetch on a miss: not again within this, so that PUTs naming
   unknown models cannot keep the agent's API busy. *)
let miss_refresh = 60.

let since_start t (a : Agent.t) =
  Option.map (fun s -> Eio.Time.now t.clock -. s) (Hashtbl.find_opt t.started a.name)

(* Fetches the agent's list now, or joins the fetch in flight; returns when
   it has ended. A failure keeps the last list. *)
let fetch_now t (a : Agent.t) =
  let p =
    match Hashtbl.find_opt t.in_flight a.name with
    | Some p -> p
    | None ->
        let p, resolver = Eio.Promise.create () in
        Hashtbl.replace t.in_flight a.name p;
        Hashtbl.replace t.started a.name (Eio.Time.now t.clock);
        Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
            Fun.protect
              ~finally:(fun () ->
                Hashtbl.remove t.in_flight a.name;
                Eio.Promise.resolve resolver ())
              (fun () ->
                let result =
                  match t.fetch a with
                  | r -> r
                  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
                  (* Never control's failure: this runs on control's switch.
                     Not quoted, as it might quote a request. *)
                  | exception _ -> Error "the fetch raised"
                in
                match result with
                | Ok models ->
                    Hashtbl.replace t.lists a.name models;
                    Logs.info (fun m -> m "models: %s's API lists %d" a.name (List.length models))
                | Error e ->
                    Logs.warn (fun m ->
                        m "models: %s's API: %s (%s)" a.name e
                          (if Hashtbl.mem t.lists a.name then "keeping the last list" else "offering its aliases")));
            `Stop_daemon);
        p
  in
  Eio.Promise.await p

let refresh t =
  List.iter
    (fun (a : Agent.t) ->
      let due =
        match since_start t a with
        | None -> true
        | Some d -> d > if Hashtbl.mem t.lists a.name then models_refresh else models_retry
      in
      if a.models_api <> None && due then fetch_now t a)
    Agent.all

let ids (a : Agent.t) l = List.map (fun (m : Models.model) -> m.id) (Models.merge ~aliases:a.aliases l)

let check_model t (a : Agent.t) name =
  let listed l = Models.listed ~aliases:a.aliases l name in
  (* The first fetch, still in flight (control just started): its list. *)
  if (not (Hashtbl.mem t.lists a.name)) && Hashtbl.mem t.in_flight a.name then fetch_now t a;
  match Hashtbl.find_opt t.lists a.name with
  | None -> `No_list
  | Some l when listed l -> `Listed
  | Some _ -> (
      let recent = match since_start t a with Some d -> d < miss_refresh | None -> false in
      if Hashtbl.mem t.in_flight a.name || not recent then fetch_now t a;
      match Hashtbl.find_opt t.lists a.name with
      | Some l when listed l -> `Listed
      | Some l -> `Unlisted (ids a l)
      | None -> `No_list)

(* The models to offer for an agent: its aliases, then its API's list
   when control has one; [None] when it has neither. *)
let models_for t (a : Agent.t) =
  match Hashtbl.find_opt t.lists a.name with
  | Some l -> Some (Models.merge ~aliases:a.aliases l, "api")
  | None when a.aliases <> [] -> Some (Models.merge ~aliases:a.aliases [], "aliases")
  | None -> None

(* GET /v1/info's [agents]. *)
let agents_json t ~image =
  `List
    (List.map
       (fun (a : Agent.t) ->
         let models, source =
           match models_for t a with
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
