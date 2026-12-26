(* Collections on a server, as Burrow_db wants them. *)

open Bson

type source = Find of Backend.query | Pipeline of { stages : Bson.t list; collation : Bson.t option }

type ops = {
  write : ordered:bool -> ?collation:Bson.t -> Backend.write list -> Backend.written;
  find_and_update :
    sort:Bson.t -> fields:Bson.t -> filters:Bson.t list -> upsert:bool -> after:bool -> ?collation:Bson.t -> Bson.t -> Bson.t -> Bson.t option;
  find_and_remove : sort:Bson.t -> fields:Bson.t -> ?collation:Bson.t -> Bson.t -> Bson.t option;
  all : source -> Bson.t list;
  iter : source -> size:int -> (Bson.t -> unit) -> unit;
  count : ?collation:Bson.t -> Bson.t -> int;
  estimated_count : unit -> int;
  distinct : ?collation:Bson.t -> string -> Bson.t -> Bson.t list;
}

type session = { tx : Client.transaction; live : Changes.t; mutable changed : string list }

type collection = {
  direct : ops;
  within : session -> ops;
  observe : ?settled:(unit -> unit) -> Backend.query -> (Observer.move -> unit) -> unit -> unit;
  latest : Backend.query -> Bson.t list;
  watch : (Backend.change -> unit) -> unit -> unit;
  fence : (unit -> unit) -> unit;
  ensure_index :
    ?partial:Bson.t -> ?expire_after:float -> ?options:(string * Bson.t) list -> ?collation:Bson.t -> name:string -> keys:Bson.t -> unique:bool ->
    sparse:bool -> unit -> unit;
  drop_index : name:string -> unit;
  index_names : unit -> string list;
  ensure_collation : Bson.t -> unit;
  ensure_validator : Bson.t option -> unit;
}

type database = { collection : string -> collection; collection_names : unit -> string list; begin_ : unit -> session }

let written answer = Client.stamp answer "operationTime"

(* a missing collection or index, for what is content if there is none *)
let unless_missing otherwise f = try f () with Query.Refused.Refused ((26 | 27), _) -> otherwise

(* ---- documents -------------------------------------------------------------------------------------- *)

let some field = function Document [] -> [] | v -> [ (field, v) ]
let collated = Option.fold ~none:[] ~some:(fun collation -> [ ("collation", collation) ])

let find_command name (q : Backend.query) =
  let positive field n = if n > 0 then [ (field, Int n) ] else [] in
  (("find", String name) :: some "filter" q.selector) @ some "sort" q.sort @ positive "skip" q.skip @ positive "limit" q.limit
  @ some "projection" q.fields @ collated q.collation

let aggregate_command name ?collation stages = [ ("aggregate", String name); ("pipeline", Array stages) ] @ collated collation

(* the collection that a pipeline writes to *)
let target stages =
  let rec name_of = function
    | String name -> Some name
    | into -> ( match get into "into" with Some into -> name_of into | None -> get_string into "coll")
  in
  match List.rev stages with Document [ (("$out" | "$merge"), into) ] :: _ -> Some (Option.value ~default:"" (name_of into)) | _ -> None

(* [reads] is for outside a transaction, where another server than the primary may answer. [wrote] is told of each collection that
   is not as it was, with the answer. *)
let ops ~db ~name ~mixes way ~(reads : Client.kind) ~wrote : ops =
  let read command = function
    | None -> Client.all way reads ~db command
    | Some (size, f) -> Client.batches way reads ~db ~size command (List.iter f); []
  in
  let from ?parts : source -> Bson.t list = function
    | Find q -> read (find_command name q) parts
    | Pipeline { stages; collation } -> (
      let command = aggregate_command name ?collation stages in
      match target stages with
      | None -> read command parts
      | Some into -> wrote into (Client.ask way Write ~db (command @ [ ("cursor", Document []) ])); [])
  in
  (* and not the command count, which a transaction does not have *)
  let count ?collation q =
    let counted = [ Document [ ("$match", q) ]; Document [ ("$count", String "n") ] ] in
    match read (aggregate_command name ?collation counted) None with r :: _ -> Client.number r "n" | [] -> 0
  in
  let find_and_modify ~sort ~fields ?collation selector what =
    let command = [ ("findAndModify", String name); ("query", selector) ] @ some "sort" sort @ some "fields" fields @ collated collation @ what in
    let answer = Client.ask way Once ~db command in
    if Option.fold ~none:0 ~some:(fun d -> Client.number d "n") (get answer "lastErrorObject") > 0 then wrote name answer;
    match get answer "value" with Some (Document _ as d) -> Some d | _ -> None
  in
  { write = Batch.write { way; db; name; mixes; wrote = wrote name };
    find_and_update =
      (fun ~sort ~fields ~filters ~upsert ~after ?collation selector change ->
        find_and_modify ~sort ~fields ?collation selector
          ([ ("update", change); ("upsert", Bool upsert); ("new", Bool after) ] @ if filters = [] then [] else [ ("arrayFilters", Array filters) ]));
    find_and_remove = (fun ~sort ~fields ?collation selector -> find_and_modify ~sort ~fields ?collation selector [ ("remove", Bool true) ]);
    all = (fun source -> from source);
    iter = (fun source ~size f -> ignore (from ~parts:(size, f) source));
    count;
    estimated_count =
      (fun () -> if reads = Plain then count (Document []) else Client.number (Client.ask way reads ~db [ ("count", String name) ]) "n");
    distinct =
      (fun ?collation key q ->
        Client.list (Client.ask way reads ~db ([ ("distinct", String name); ("key", String key); ("query", q) ] @ collated collation)) "values") }

(* ---- indexes and rules --------------------------------------------------------------------------------- *)

(* what the server says of a collection that is there *)
let described client ~db name =
  match Client.all (Client.any client) Primary ~db [ ("listCollections", Int 1); ("filter", Document [ ("name", String name) ]) ] with
  | collection :: _ -> Some collection
  | [] -> None

let option field collection = Option.bind (get collection "options") (fun options -> get options field)

let collation client ~db name = Option.bind (Option.bind (described client ~db name) (option "collation")) Query.Collation.of_bson

let ensure_collation client ~db name wanted =
  let said = Query.Collation.of_collection wanted in
  let rec ensure ~again =
    match described client ~db name with
    | Some there when Query.Collation.same said (Option.bind (option "collation" there) Query.Collation.of_bson) -> ()
    | Some _ -> Query.Refused.refuse 48 "Collection %s is there already, with another collation" name
    | None -> (
      try ignore (Client.ask (Client.any client) Write ~db (("create", String name) :: collated (Option.map (fun _ -> wanted) said)))
      with Query.Refused.Refused (48, _) when again -> ensure ~again:false (* somebody else was faster *))
  in
  ensure ~again:true

(* A [collMod] waits for all who are in the collection, and takes more rights than a program usually has. So it is not sent if the
   validator is there already. With [moderate], documents from before it can still be changed. *)
let ensure_validator client ~db name schema =
  let wanted = Option.value ~default:(Document []) schema in
  let set verb = ignore (Client.ask (Client.any client) Write ~db [ (verb, String name); ("validator", wanted); ("validationLevel", String "moderate") ]) in
  let is_there collection =
    Option.value ~default:(Document []) (option "validator" collection) = wanted
    && (schema = None || option "validationLevel" collection = Some (String "moderate"))
  in
  match described client ~db name with
  | Some collection -> if not (is_there collection) then set "collMod"
  | None when schema = None -> ()
  | None -> ( try set "create" with Query.Refused.Refused (48, _) -> set "collMod")

let ensure_index run coll ?partial ?expire_after ?(options = []) ?collation ~name ~keys ~unique ~sparse () =
  let on flag b = if b then [ (flag, Bool true) ] else [] in
  let some field = Option.fold ~none:[] ~some:(fun v -> [ (field, v) ]) in
  let index =
    [ ("key", keys); ("name", String name) ] @ on "unique" unique @ on "sparse" sparse @ some "partialFilterExpression" partial
    @ some "expireAfterSeconds" (Option.map (fun s -> Float s) expire_after) @ options @ collated collation
  in
  (* one of columns only makes faster what is answered without it as well, and a MongoDB server has none *)
  if not (Query.Columnstore.is_one (Bson.fields keys)) then ignore (run [ ("createIndexes", String coll); ("indexes", Array [ Document index ]) ])

let index_names client ~db name =
  unless_missing [] (fun () ->
      List.filter_map (fun d -> get_string d "name") (Client.all (Client.any client) Primary ~db [ ("listIndexes", String name) ]))

let collection_names client ~db =
  let there = Client.all (Client.any client) Primary ~db [ ("listCollections", Int 1); ("nameOnly", Bool true); ("filter", Document [ ("type", String "collection") ]) ] in
  List.filter (fun name -> not (String.starts_with ~prefix:"system." name)) (List.filter_map (fun one -> get_string one "name") there)

(* ------------------------------------------------------------------------------------------------------------ *)

let collection client live ~db ~mixes name : collection =
  let any = Client.any client in
  let run = Client.ask any Write ~db in
  { direct = ops ~db ~name ~mixes any ~reads:Read ~wrote:(fun name answer -> Changes.wrote live name ~at:(written answer));
    within =
      (fun session ->
        let wrote name _ = if not (List.mem name session.changed) then session.changed <- name :: session.changed in
        ops ~db ~name ~mixes (Client.within session.tx) ~reads:Plain ~wrote);
    observe = Changes.observe live name ~collation:(fun () -> collation client ~db name) ~command:(find_command name);
    latest = (fun q -> Changes.latest live (find_command name q));
    watch = Changes.watch live name;
    fence = Changes.fence live name;
    ensure_index = ensure_index run name;
    drop_index = (fun ~name:index -> unless_missing () (fun () -> ignore (run [ ("dropIndexes", String name); ("index", String index) ])));
    index_names = (fun () -> index_names client ~db name);
    ensure_collation = ensure_collation client ~db name;
    ensure_validator = ensure_validator client ~db name }

let commit { tx; live; changed } =
  let at = written (Client.commit tx) in
  List.iter (Changes.wrote live ~at) changed

let abort session = Client.abort session.tx

let connect ~sw ~uri ~db =
  let client = Client.connect ~sw uri in
  let live = Changes.create ~sw client ~db in
  { collection = collection client live ~db ~mixes:(Atomic.make true); collection_names = (fun () -> collection_names client ~db); begin_ = (fun () -> { tx = Client.begin_ client; live; changed = [] }) }
