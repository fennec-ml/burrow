type index = {
  spec : Query.Key.spec;
  table : Store.db;
  mutable multikey : bool;
  mutable cut : bool;
  mutable ready : bool;
}

type collection = {
  name : string;
  mutable records : Store.db option;
  mutable listed : bool;
  mutable life : int;
  mutable long_ids : bool;
  mutable indexes : index list;
  mutable validation : Validation.t option;
  fan : (int * change) Fanout.t;
}

and change = { before : Bson.t option; after : Bson.t option }

module Names = Map.Make (String)

(* Looking up a collection takes no lock: the map is replaced, never changed. *)
type t = { meta : Store.db; collections : collection Names.t Atomic.t; mutable generation : string }

type +'m work = {
  txn : 'm Store.txn;
  mutable created : (collection * Store.db) list;
  mutable built : index list;
  mutable changes : (collection * change) list;
  mutable undo : (unit -> unit) list;
  mutable after : (unit -> unit) list;
  mutable pace : (unit -> unit) option;
  mutable clash : (Query.Key.spec * Bson.t list) option;
  mutable invalid : Bson.t option;
  mutable unchecked : bool;
}
  constraint 'm = [< `R | `W ]

let work txn = { txn; created = []; built = []; changes = []; undo = []; after = []; pace = None; clash = None; invalid = None; unchecked = false }
let keep_pace w = match w.pace with Some pace -> pace () | None -> ()
let usable w index = index.ready || List.memq index w.built
let table w c = match c.records with Some _ as r -> r | None -> List.assq_opt c w.created

exception Other_format of string

(* ---- on disk ------------------------------------------------------------------------------------

   One table says what there is: "c" 0 collection, and "i" 0 collection 0 index. The names of tables cannot hold a zero
   byte, so there the length of the collection's name keeps the two apart. *)

let format = "2"
let collection_key name = "c\000" ^ name
let index_key coll name = "i\000" ^ coll ^ "\000" ^ name
let records_table name = "rec:" ^ name
let index_table coll name = Printf.sprintf "idx:%d:%s:%s" (String.length coll) coll name

let generation meta txn = Option.value ~default:"" (Store.get txn meta "generation")
let fresh t txn = String.equal (generation t.meta txn) t.generation

(* Any change here: other processes compare the number, and so do readers in other domains, for whom it must not be ahead of
   what is in memory. *)
let touch t w =
  let next = string_of_int (1 + Option.value ~default:0 (int_of_string_opt (generation t.meta w.txn))) in
  Store.put w.txn t.meta "generation" next;
  w.after <- (fun () -> t.generation <- next) :: w.after

let save_collection t w c ~long_ids ~validation =
  let options = match validation with Some v -> Bson.fields (Validation.options v) | None -> [] in
  Store.put w.txn t.meta (collection_key c.name) (Codec.encode (Bson.doc (("longIds", Bson.Bool long_ids) :: options)));
  touch t w

let save_index t w c spec ~multikey ~cut ~ready =
  let flags = [ ("multikey", Bson.Bool multikey); ("cut", Bson.Bool cut); ("ready", Bson.Bool ready) ] in
  let doc = Bson.doc [ ("spec", Bson.doc (Query.Key.description spec)); ("flags", Bson.doc flags) ] in
  Store.put w.txn t.meta (index_key c.name spec.name) (Codec.encode doc);
  touch t w

(* ---- collections ----------------------------------------------------------------------------------- *)

let nothing name =
  { name; records = None; listed = false; life = 0; long_ids = false; indexes = []; validation = None; fan = Fanout.create () }

let made w c = match w with Some w -> List.mem_assq c w.created | None -> false

let existing ?within t name =
  match Names.find_opt name (Atomic.get t.collections) with Some c when c.listed || made within c -> Some c | _ -> None

let rec collection t name =
  let known = Atomic.get t.collections in
  match Names.find_opt name known with
  | Some c -> c
  | None ->
    let c = nothing name in
    if Atomic.compare_and_set t.collections known (Names.add name c known) then c else collection t name

let all t = List.filter (fun c -> c.listed) (List.map snd (Names.bindings (Atomic.get t.collections)))

let forget c =
  if c.listed then c.life <- c.life + 1;
  c.listed <- false;
  c.indexes <- [];
  c.validation <- None;
  c.long_ids <- false

let load t txn =
  t.generation <- generation t.meta txn;
  let flag doc name = Bson.get_bool doc name = Some true in
  let entries prefix = Store.entries_of txn t.meta { lo = prefix ^ "\000"; hi = Some (prefix ^ "\001") } in
  let after n s = String.sub s n (String.length s - n) in
  let listed =
    Seq.map
      (fun (key, data) ->
        let c = collection t (after 2 key) and doc = Codec.decode data in
        c.records <- Store.existing txn (records_table c.name);
        c.long_ids <- flag doc "longIds";
        c.validation <- Validation.of_options doc;
        (c, ref []))
      (entries "c")
    |> List.of_seq
  in
  Seq.iter
    (fun (key, data) ->
      let doc = Codec.decode data in
      let part name = Option.value ~default:Bson.Null (Bson.get doc name) in
      let coll = after 2 key in
      let coll = String.sub coll 0 (String.index coll '\000') in
      match List.find_opt (fun (c, _) -> c.name = coll) listed with
      | None -> ()
      | Some (_, indexes) ->
        let spec = Query.Key.of_description (part "spec") and flags = part "flags" in
        let table = Option.get (Store.existing txn (index_table coll spec.name)) in
        indexes := { spec; table; multikey = flag flags "multikey"; cut = flag flags "cut"; ready = flag flags "ready" } :: !indexes)
    (entries "i");
  List.iter (fun (c, indexes) -> c.indexes <- List.rev !indexes) listed;
  Names.iter (fun _ c -> if List.exists (fun (l, _) -> l == c) listed then c.listed <- true else forget c) (Atomic.get t.collections)

let reload = load

let open_ store =
  let txn = Store.begin_write store in
  match
    let meta = Store.db txn "meta" in
    (match Store.get txn meta "format" with
     | Some f when f = format -> ()
     | Some f -> raise (Other_format (Printf.sprintf "the database has format %s, and this Burrow reads format %s" f format))
     | None when Store.entries txn meta = 0 -> Store.put txn meta "format" format
     | None -> raise (Other_format "the database is from before Burrow 0.1, which cannot read it"));
    let t = { meta; collections = Atomic.make Names.empty; generation = "" } in
    load t txn;
    t
  with
  | t -> Store.commit store txn; t
  | exception e -> Store.abort txn; raise e

let create t w c =
  match (List.assq_opt c w.created, c.records) with
  | Some db, _ -> db
  | None, Some db when c.listed -> db
  | None, records ->
    let db = match records with Some db -> db | None -> Store.db w.txn (records_table c.name) in
    w.created <- (c, db) :: w.created;
    save_collection t w c ~long_ids:c.long_ids ~validation:c.validation;
    let after () =
      c.records <- Some db;
      c.listed <- true
    in
    w.after <- after :: w.after;
    db

let drop t w c =
  Option.iter (Store.clear w.txn) (table w c);
  List.iter
    (fun i ->
      Store.clear w.txn i.table;
      ignore (Store.del w.txn t.meta (index_key c.name i.spec.name)))
    c.indexes;
  ignore (Store.del w.txn t.meta (collection_key c.name));
  touch t w;
  w.after <- (fun () -> forget c) :: w.after

let copy (w : [ `W ] work) from into =
  Store.clear w.txn into;
  Seq.iter (fun (key, data) -> Store.put w.txn into key data) (Store.entries_of w.txn from Store.everything)

(* [into] is not listed, or dropped in the same transaction *)
let rename t w c into =
  let records = Store.db w.txn (records_table into.name) in
  Option.iter (fun from -> copy w from records) (table w c);
  let long_ids = c.long_ids and validation = c.validation in
  save_collection t w into ~long_ids ~validation;
  let index i =
    let table = Store.db w.txn (index_table into.name i.spec.name) in
    copy w i.table table;
    save_index t w into i.spec ~multikey:i.multikey ~cut:i.cut ~ready:i.ready;
    { i with table }
  in
  let indexes = List.map index c.indexes in
  drop t w c;
  let after () =
    into.records <- Some records;
    into.long_ids <- long_ids;
    into.validation <- validation;
    into.indexes <- indexes;
    into.listed <- true
  in
  w.after <- after :: w.after

let set_validation t w c v =
  ignore (create t w c);
  save_collection t w c ~long_ids:c.long_ids ~validation:v;
  let was = c.validation in
  c.validation <- v;
  w.undo <- (fun () -> c.validation <- was) :: w.undo

let note_long_ids t w c =
  if not c.long_ids then begin
    c.long_ids <- true;
    w.undo <- (fun () -> c.long_ids <- false) :: w.undo;
    save_collection t w c ~long_ids:true ~validation:c.validation
  end

(* ---- indexes ------------------------------------------------------------------------------------------ *)

(* Only a writer changes them, and there is one: what it writes next has to find them as it left them. *)
let set_indexes w c indexes =
  let was = c.indexes in
  c.indexes <- indexes;
  w.undo <- (fun () -> c.indexes <- was) :: w.undo

let add_index t w c (spec : Query.Key.spec) ~ready =
  ignore (create t w c);
  let table = Store.db w.txn (index_table c.name spec.name) in
  (* what a dropped one of this name may have left *)
  Store.clear w.txn table;
  save_index t w c spec ~multikey:false ~cut:false ~ready;
  let index = { spec; table; multikey = false; cut = false; ready = false } in
  set_indexes w c (c.indexes @ [ index ]);
  (* others may not ask it before it is on disk *)
  if ready then begin
    w.built <- index :: w.built;
    w.after <- (fun () -> index.ready <- true) :: w.after
  end;
  index

let drop_index t w c index =
  Store.clear w.txn index.table;
  ignore (Store.del w.txn t.meta (index_key c.name index.spec.name));
  touch t w;
  set_indexes w c (List.filter (fun i -> i != index) c.indexes)

(* Its entries stay: this is for what they do not depend on. *)
let set_spec t w c index spec =
  save_index t w c spec ~multikey:index.multikey ~cut:index.cut ~ready:(usable w index);
  let changed = { index with spec } in
  set_indexes w c (List.map (fun i -> if i == index then changed else i) c.indexes)

let set_ready t w c index =
  save_index t w c index.spec ~multikey:index.multikey ~cut:index.cut ~ready:true;
  w.after <- (fun () -> index.ready <- true) :: w.after

let note w t c index ~multikey ~cut =
  if (multikey && not index.multikey) || (cut && not index.cut) then begin
    let was = (index.multikey, index.cut) in
    index.multikey <- index.multikey || multikey;
    index.cut <- index.cut || cut;
    w.undo <- (fun () -> index.multikey <- fst was; index.cut <- snd was) :: w.undo;
    save_index t w c index.spec ~multikey:index.multikey ~cut:index.cut ~ready:(usable w index)
  end
