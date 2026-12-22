(* A collection on a server, as Burrow_db's driver. *)

module Coll = Collection

type Burrow_db.Driver.raw += Session of Coll.session

let session = function Session s -> s | _ -> invalid_arg "Burrow_mongoc: a session of another driver"
let count_in reply = match Bson.get reply "n" with Some v -> ( match Bson.as_float v with Some f -> int_of_float f | None -> 0) | None -> 0

let opts (q : Backend.query) =
  let some name = function Bson.Document [] -> [] | v -> [ (name, v) ] in
  let positive name n = if n > 0 then [ (name, Bson.Int n) ] else [] in
  Bson.Document (some "sort" q.sort @ positive "skip" q.skip @ positive "limit" q.limit @ some "projection" q.fields)

let ops (c : Coll.t) ~command ~insert ~find ~aggregate : Burrow_db.Driver.ops =
  let run verb fields = command (Bson.Document ((verb, Bson.String c.name) :: fields)) in
  let find (q : Backend.query) = find ~filter:q.selector ~opts:(opts q) in
  { insert = (fun d -> ignore (insert d));
    update =
      (fun ~multi ~upsert q u ->
        let one = Bson.Document [ ("q", q); ("u", u); ("multi", Bool multi); ("upsert", Bool upsert) ] in
        count_in (run "update" [ ("updates", Array [ one ]) ]));
    remove = (fun q -> count_in (run "delete" [ ("deletes", Array [ Document [ ("q", q); ("limit", Int 0) ] ]) ]));
    find;
    find_one = (fun q -> match find { q with limit = 1 } with d :: _ -> Some d | [] -> None);
    count = (fun q -> count_in (run "count" [ ("query", q) ]));
    aggregate;
    distinct =
      (fun key q ->
        match Bson.get (run "distinct" [ ("key", Bson.String key); ("query", q) ]) "values" with Some (Array vs) -> vs | _ -> []) }

(* moderate: documents from before the schema can still be changed *)
let ensure_validator (c : Coll.t) = function
  | None -> ()
  | Some schema ->
    let run verb =
      ignore
        (Client.command c.client ~db:c.db
           (Bson.Document [ (verb, String c.name); ("validator", schema); ("validationLevel", String "moderate") ]))
    in
    (try run "create" with Failure _ -> run "collMod")

let collection client ~db name : Burrow_db.Driver.collection =
  let c = Coll.create client ~db ~name in
  { direct =
      ops c
        ~command:(Client.command client ~db)
        ~insert:(Coll.insert_one c)
        ~find:(fun ~filter ~opts -> Coll.find c ~filter ~opts ())
        ~aggregate:(fun stages -> Coll.aggregate c ~pipeline:(Array stages) ());
    within =
      (fun raw ->
        let s = session raw in
        let aggregate stages = Coll.aggregate_s s c ~pipeline:(Array stages) () in
        (* the count command is not allowed in a transaction *)
        let count q =
          match aggregate [ Bson.doc [ ("$match", q) ]; Bson.doc [ ("$count", Bson.str "n") ] ] with r :: _ -> count_in r | [] -> 0
        in
        { (ops c ~command:(Coll.command_s s ~db) ~insert:(Coll.insert_one_s s c)
          ~find:(fun ~filter ~opts -> Coll.find_s s c ~filter ~opts ())
          ~aggregate) with count });
    observe_changes =
      (fun { selector; sort; skip; limit; fields } ~added ~changed ~removed ->
        let h = Live.observe_changes (Live.query c ~selector ~sort ~skip ~limit ~fields) ~added ~changed ~removed () in
        { Backend.stop = h.Live.stop });
    fence = (fun k -> k ());
    ensure_index =
      (fun ~name ~keys ~unique ~sparse ->
        let on flag b = if b then [ (flag, Bson.Bool true) ] else [] in
        ignore (Coll.create_index c ~keys ~opts:(on "unique" unique @ on "sparse" sparse) ~name ()));
    drop_index = (fun ~name -> Coll.drop_index c ~name);
    index_names = (fun () -> List.filter_map (fun d -> Bson.get_string d "name") (Coll.list_indexes c));
    ensure_validator = ensure_validator c }

let connect ~sw ~uri ~db : Burrow_db.Driver.database =
  Live.set_switch sw;
  let client = Client.connect ~uri () in
  { collection = collection client ~db;
    begin_ =
      (fun () ->
        let s = Coll.start_session (Coll.create client ~db ~name:"") in
        { raw = Session s; commit = (fun () -> Coll.commit_session s); abort = (fun () -> Coll.abort_session s) }) }
