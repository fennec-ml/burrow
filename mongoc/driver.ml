(* Collections on a server, as Burrow_db wants them. *)

open Bson

type Burrow_db.Driver.raw += Transaction of { tx : Client.transaction; mutable changed : string list }

let written answer = Client.stamp answer "operationTime"

let number answer name = Option.value ~default:0 (get_int answer name)

(* a missing collection or index, for what is content if there is none *)
let unless_missing otherwise f = try f () with Query.Refused.Refused ((26 | 27), _) -> otherwise

let find_command name (q : Backend.query) =
  let some field = function Document [] -> [] | v -> [ (field, v) ] in
  let positive field n = if n > 0 then [ (field, Int n) ] else [] in
  (("find", String name) :: some "filter" q.selector) @ some "sort" q.sort @ positive "skip" q.skip @ positive "limit" (abs q.limit)
  @ some "projection" q.fields

let writes stages = match List.rev stages with Document ((("$out" | "$merge"), _) :: _) :: _ -> true | _ -> false

(* [reads] is for outside a transaction, where another server than the primary may answer *)
let ops ~db ~name way ~(reads : Client.kind) ~wrote : Burrow_db.Driver.ops =
  let run kind verb fields = Client.ask way kind ~db ((verb, String name) :: fields) in
  let aggregate stages = Client.all way (if writes stages then Write else reads) ~db [ ("aggregate", String name); ("pipeline", Array stages) ] in
  { insert = (fun d -> wrote (run Once "insert" [ ("documents", Array [ d ]) ]));
    update =
      (fun ~multi ~upsert ?filters q u ->
        let filters = match filters with Some (_ :: _ as l) -> [ ("arrayFilters", Array l) ] | _ -> [] in
        let one = Document ([ ("q", q); ("u", u); ("multi", Bool multi); ("upsert", Bool upsert) ] @ filters) in
        let answer = run (if multi then Write else Once) "update" [ ("updates", Array [ one ]) ] in
        if number answer "nModified" > 0 || get answer "upserted" <> None then wrote answer;
        number answer "n");
    remove =
      (fun q ->
        let answer = run Write "delete" [ ("deletes", Array [ Document [ ("q", q); ("limit", Int 0) ] ]) ] in
        if number answer "n" > 0 then wrote answer;
        number answer "n");
    find = (fun q -> Client.all way reads ~db (find_command name q));
    iter = (fun q ~size f -> Client.batches way reads ~db ~size (find_command name q) (List.iter f));
    (* and not the command count, which a transaction does not have *)
    count =
      (fun q ->
        match aggregate [ Document [ ("$match", q) ]; Document [ ("$count", String "n") ] ] with r :: _ -> number r "n" | [] -> 0);
    aggregate;
    distinct = (fun key q -> Option.value ~default:[] (get_list (run reads "distinct" [ ("key", String key); ("query", q) ]) "values")) }

(* moderate: documents from before the schema can still be changed *)
let ensure_validator run name schema =
  let set verb schema = ignore (run [ (verb, String name); ("validator", schema); ("validationLevel", String "moderate") ]) in
  match schema with
  | None -> unless_missing () (fun () -> set "collMod" (Document []))
  | Some schema -> (
    try set "collMod" schema
    with Query.Refused.Refused (26, _) -> ( try set "create" schema with Query.Refused.Refused (48, _) -> set "collMod" schema))

let ensure_index run coll ?partial ?expire_after ~name ~keys ~unique ~sparse () =
  let on flag b = if b then [ (flag, Bool true) ] else [] in
  let some field = Option.fold ~none:[] ~some:(fun v -> [ (field, v) ]) in
  let index =
    [ ("key", keys); ("name", String name) ] @ on "unique" unique @ on "sparse" sparse @ some "partialFilterExpression" partial
    @ some "expireAfterSeconds" (Option.map (fun s -> Float s) expire_after)
  in
  ignore (run [ ("createIndexes", String coll); ("indexes", Array [ Document index ]) ])

let index_names client ~db name =
  unless_missing [] (fun () ->
      List.filter_map (fun d -> get_string d "name") (Client.all (Client.any client) Plain ~db [ ("listIndexes", String name) ]))

let collection client live ~db name : Burrow_db.Driver.collection =
  let run = Client.run client ~db in
  let any = Client.any client in
  { direct = ops ~db ~name any ~reads:Read ~wrote:(fun answer -> Live.wrote live name ~at:(written answer));
    within =
      (function
       | Transaction t ->
         let wrote _ = if not (List.mem name t.changed) then t.changed <- name :: t.changed in
         ops ~db ~name (Client.within t.tx) ~reads:Plain ~wrote
       | _ -> invalid_arg "Burrow_mongoc: a transaction of another driver");
    observe_changes = Live.observe live name ~command:(find_command name);
    fence = Live.fence live name;
    ensure_index = ensure_index run name;
    drop_index = (fun ~name:index -> unless_missing () (fun () -> ignore (run [ ("dropIndexes", String name); ("index", String index) ])));
    index_names = (fun () -> index_names client ~db name);
    ensure_validator = ensure_validator run name }

let connect ~sw ~uri ~db : Burrow_db.Driver.database =
  let client = Client.connect ~sw uri in
  let live = Live.create ~sw client ~db in
  { collection = collection client live ~db;
    begin_ =
      (fun () ->
        let tx = Client.begin_ client in
        let raw = Transaction { tx; changed = [] } in
        let commit () =
          let at = written (Client.commit tx) in
          match raw with Transaction t -> List.iter (Live.wrote live ~at) t.changed | _ -> ()
        in
        { raw; commit; abort = (fun () -> Client.abort tx) }) }
