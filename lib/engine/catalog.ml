type index = {
  spec : Query.Key.spec;
  table : Store.db;
  mutable arrays : int list;
  mutable cut : bool;
  mutable ready : bool;
  mutable building : Filling.t option;
}

type collection = {
  name : string;
  mutable records : Store.db option;
  mutable listed : bool;
  mutable life : int;
  mutable long_ids : bool;
  mutable indexes : index list;
  mutable collation : Query.Collation.t option;
  mutable validation : Validation.t option;
  mutable kind : Kind.t;
  mutable images : bool;
  mutable uuid : string;
  live : Live.t;
  bell : Bell.t;
  mutable logged : int;
}

module Names = Map.Make (String)

(* Looking up a collection takes no lock: the map is replaced, never changed. *)
type t = { meta : Store.db; bell : Bell.t; collections : collection Names.t Atomic.t; mutable generation : string }

type hint = { on : string; index : string; min : Bson.t option; max : Bson.t option; collation : Query.Collation.t option }

type +'m work = {
  txn : 'm Store.txn;
  mutable created : (collection * Store.db) list;
  mutable kinds : (collection * Kind.t) list;
  mutable built : index list;
  mutable log : Oplog.added;
  mutable touched : (collection * Live.written list option) list;
  mutable kept : int;
  mutable undo : (unit -> unit) list;
  mutable after : (unit -> unit) list;
  mutable pace : (unit -> unit) option;
  mutable effort : Effort.t option;
  mutable hint : hint option;
  mutable clash : (Query.Key.spec * Bson.t list) option;
  mutable invalid : Bson.t option;
  mutable unchecked : bool;
  mutable verbatim : bool;
}
  constraint 'm = [< `R | `W ]

let work ?(log = Oplog.nothing) txn =
  { txn; created = []; kinds = []; built = []; log; touched = []; kept = 0; undo = []; after = []; pace = None; effort = None; hint = None; clash = None;
    invalid = None; unchecked = false; verbatim = false }

(* ---- what has changed -------------------------------------------------------------------------------- *)

(* What more documents have become is found out from the two states then, which takes no memory. *)
let most_kept = 1000

let touch w c changes =
  w.touched <- (match w.touched with [] -> [ (c, changes) ] | (last, _) :: rest when last == c -> (c, changes) :: rest | all -> (c, changes) :: List.remove_assq c all)

let nothing_yet c = if Live.is_observed c.live then Some [] else None
let is_about w c = if not (List.mem_assq c w.touched) then touch w c (nothing_yet c)

let changed w c ?before ?after () =
  match w.touched with
  | (last, None) :: _ when last == c -> ()
  | all -> (
    match Option.value ~default:(nothing_yet c) (List.assq_opt c all) with
    | Some changes when w.kept < most_kept ->
      w.kept <- w.kept + 1;
      touch w c (Some (Live.written ?before ?after () :: changes))
    | _ -> touch w c None)

let is_there w c = c.listed || List.mem_assq c w.created
let changed_much w c = touch w c None

let keep_pace w = match w.pace with Some pace -> pace () | None -> ()
let usable w index = index.ready || List.memq index w.built
let table w c = match c.records with Some _ as r -> r | None -> List.assq_opt c w.created
let kind w c = match w.kinds with [] -> c.kind | changed -> Option.value ~default:c.kind (List.assq_opt c changed)

exception Other_format of string

(* ---- on disk ------------------------------------------------------------------------------------

   One table says what there is: "c" 0 collection, "i" 0 collection 0 index, and "n" 0 collection for one that is counted. The
   names of tables cannot hold a zero byte, so there the length of the collection's name keeps the two apart. *)

let format = "3"
let collection_key name = "c\000" ^ name
let index_key coll name = "i\000" ^ coll ^ "\000" ^ name
let tally_key name = "n\000" ^ name
let records_table name = "rec:" ^ name
let index_table coll name = Printf.sprintf "idx:%d:%s:%s" (String.length coll) coll name

let generation meta txn = Option.value ~default:"" (Store.get txn meta "generation")
let fresh t txn = String.equal (generation t.meta txn) t.generation

(* Any change here: other processes compare the number, and so do readers in other domains, for whom it must not be ahead of
   what is in memory. *)
let announce t w =
  let next = string_of_int (1 + Option.value ~default:0 (int_of_string_opt (generation t.meta w.txn))) in
  Store.put w.txn t.meta "generation" next;
  w.after <- (fun () -> t.generation <- next) :: w.after

(* [c] as it is in this transaction, or under another name *)
let images = "changeStreamPreAndPostImages"

(* in the order that MongoDB has them in *)
let options c (kind : Kind.t) =
  let of_kind = Kind.options kind in
  let first, last = match kind with View _ | Capped _ -> (of_kind, []) | Ordinary | Clustered _ | Series _ -> ([], of_kind) in
  first
  @ (if c.images then [ (images, Bson.doc [ ("enabled", Bool true) ]) ] else [])
  @ Option.fold ~none:[] ~some:(fun v -> Bson.fields (Validation.options v)) c.validation
  @ Option.fold ~none:[] ~some:(fun collation -> [ ("collation", Query.Collation.to_bson collation) ]) c.collation
  @ last

let save_collection t w ?name c =
  let own = [ ("longIds", Bson.Bool c.long_ids); ("uuid", Bson.Binary { subtype = 4; data = c.uuid }) ] in
  Store.put w.txn t.meta (collection_key (Option.value ~default:c.name name)) (Codec.encode (Bson.doc (own @ options c (kind w c))));
  announce t w

let save_index t w c spec ~arrays ~cut ~ready =
  let flags = [ ("arrays", Bson.Array (List.map Bson.int arrays)); ("cut", Bson.Bool cut); ("ready", Bson.Bool ready) ] in
  let doc = Bson.doc [ ("spec", Bson.doc (Query.Key.description spec)); ("flags", Bson.doc flags) ] in
  Store.put w.txn t.meta (index_key c.name spec.name) (Codec.encode doc);
  announce t w

(* ---- collections ----------------------------------------------------------------------------------- *)

(* random, of version 4 *)
let new_uuid () =
  let bytes = Bytes.init 16 (fun _ -> Char.chr (int_of_float (Query.Id.random () *. 256.))) in
  let mark i ~keep bits = Bytes.set_uint8 bytes i (Bytes.get_uint8 bytes i land keep lor bits) in
  mark 6 ~keep:0x0f 0x40;
  mark 8 ~keep:0x3f 0x80;
  Bytes.unsafe_to_string bytes

let nothing t name =
  { name; records = None; listed = false; life = 0; long_ids = false; indexes = []; collation = None; validation = None; kind = Kind.ordinary; images = false;
    uuid = new_uuid (); live = Live.create (); bell = Bell.make ~above:t.bell (); logged = 0 }

let made w c = match w with Some w -> List.mem_assq c w.created | None -> false

let existing ?within t name =
  match Names.find_opt name (Atomic.get t.collections) with Some c when c.listed || made within c -> Some c | _ -> None

let rec collection t name =
  let known = Atomic.get t.collections in
  match Names.find_opt name known with
  | Some c -> c
  | None ->
    let c = nothing t name in
    if Atomic.compare_and_set t.collections known (Names.add name c known) then c else collection t name

let named t = List.map snd (Names.bindings (Atomic.get t.collections))
let all t = List.filter (fun c -> c.listed) (named t)

let forget c =
  if c.listed then c.life <- c.life + 1;
  c.listed <- false;
  c.indexes <- [];
  c.collation <- None;
  c.validation <- None;
  c.kind <- Kind.ordinary;
  c.images <- false;
  c.uuid <- new_uuid ();
  c.long_ids <- false

let has_images options = Option.bind (Bson.get options images) (fun d -> Bson.get_bool d "enabled") = Some true
let collation options = Option.bind (Bson.get options "collation") Query.Collation.of_bson
let filling ~ready = if ready then None else Some (Filling.create ())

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
        c.collation <- collation doc;
        c.validation <- Option.map (Validation.collated c.collation) (Validation.of_options doc);
        c.kind <- Kind.of_options doc;
        c.images <- has_images doc;
        c.uuid <- (match Bson.get doc "uuid" with Some (Binary { data; _ }) -> data | _ -> c.uuid);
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
        let arrays = List.map (function Bson.Int n -> n | _ -> -1) (Option.value ~default:[] (Bson.get_list flags "arrays")) in
        let ready = flag flags "ready" in
        indexes := { spec; table; arrays; cut = flag flags "cut"; ready; building = filling ~ready } :: !indexes)
    (entries "i");
  List.iter (fun (c, indexes) -> c.indexes <- List.rev !indexes) listed;
  Names.iter (fun _ c -> if List.exists (fun (l, _) -> l == c) listed then c.listed <- true else forget c) (Atomic.get t.collections)

let reload = load

let open_ ~bell store =
  let txn = Store.begin_write store in
  match
    let meta = Store.db txn "meta" in
    (match Store.get txn meta "format" with
     | Some f when f = format -> ()
     | Some f -> raise (Other_format (Printf.sprintf "the database has format %s, and this Burrow reads format %s" f format))
     | None when Store.entries txn meta = 0 -> Store.put txn meta "format" format
     | None -> raise (Other_format "the database is from before Burrow 0.1, which cannot read it"));
    let t = { meta; bell; collections = Atomic.make Names.empty; generation = "" } in
    load t txn;
    t
  with
  | t -> ignore (Store.commit txn); t
  | exception e -> Store.abort txn; raise e

let create t w c =
  match (List.assq_opt c w.created, c.records) with
  | Some db, _ -> db
  | None, Some db when c.listed -> db
  | None, records ->
    let db = match records with Some db -> db | None -> Store.db w.txn (records_table c.name) in
    w.created <- (c, db) :: w.created;
    save_collection t w c;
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
  ignore (Store.del w.txn t.meta (tally_key c.name));
  announce t w;
  w.after <- (fun () -> forget c) :: w.after

let copy (w : [ `W ] work) from into =
  Store.clear w.txn into;
  Seq.iter (fun (key, data) -> Store.put w.txn into key data) (Store.entries_of w.txn from Store.everything)

(* The indexes are usable, and [into] is not listed, or dropped in the same transaction. *)
let rename t w c into =
  let records = Store.db w.txn (records_table into.name) in
  Option.iter (fun from -> copy w from records) (table w c);
  Option.iter (Store.put w.txn t.meta (tally_key into.name)) (Store.get w.txn t.meta (tally_key c.name));
  save_collection t w ~name:into.name c;
  let { long_ids; collation; validation; images; uuid; _ } = c and kind = kind w c in
  let index i =
    let table = Store.db w.txn (index_table into.name i.spec.name) in
    copy w i.table table;
    save_index t w into i.spec ~arrays:i.arrays ~cut:i.cut ~ready:true;
    { i with table; ready = true }
  in
  let indexes = List.map index c.indexes in
  drop t w c;
  let after () =
    into.records <- Some records;
    into.long_ids <- long_ids;
    into.collation <- collation;
    into.validation <- validation;
    into.kind <- kind;
    into.images <- images;
    into.uuid <- uuid;
    into.indexes <- indexes;
    into.listed <- true
  in
  w.after <- after :: w.after

(* [now] is one of its options, which only writers go by *)
let set t w c ~was ~now assign =
  ignore (create t w c);
  assign now;
  w.undo <- (fun () -> assign was) :: w.undo;
  save_collection t w c

let set_validation t w c v = set t w c ~was:c.validation ~now:(Option.map (Validation.collated c.collation) v) (fun v -> c.validation <- v)
let set_images t w c images = set t w c ~was:c.images ~now:images (fun images -> c.images <- images)

(* before anybody else knows of the collection *)
let set_collation t w c collation = set t w c ~was:c.collation ~now:collation (fun collation -> c.collation <- collation)

let set_uuid w c uuid =
  let was = c.uuid in
  c.uuid <- uuid;
  w.undo <- (fun () -> c.uuid <- was) :: w.undo

(* Readers go by it, so it is known to this transaction alone until that is committed. *)
let set_kind t w c kind =
  ignore (create t w c);
  w.kinds <- (c, kind) :: w.kinds;
  save_collection t w c;
  w.after <- (fun () -> c.kind <- kind) :: w.after

let note_long_ids t w c =
  if not c.long_ids then begin
    c.long_ids <- true;
    w.undo <- (fun () -> c.long_ids <- false) :: w.undo;
    save_collection t w c
  end

(* ---- counting --------------------------------------------------------------------------------------------- *)

type tally = { next : int; bytes : int }

let tally t w c =
  match Store.get w.txn t.meta (tally_key c.name) with
  | Some s -> { next = Int64.to_int (String.get_int64_be s 0); bytes = Int64.to_int (String.get_int64_be s 8) }
  | None -> { next = 1; bytes = 0 }

let set_tally t w c { next; bytes } =
  let s = Bytes.create 16 in
  Bytes.set_int64_be s 0 (Int64.of_int next);
  Bytes.set_int64_be s 8 (Int64.of_int bytes);
  Store.put w.txn t.meta (tally_key c.name) (Bytes.unsafe_to_string s)

(* ---- indexes ------------------------------------------------------------------------------------------ *)

(* Only a writer changes them, and there is one: what it writes next has to find them as it left them. *)
let set_indexes w c indexes =
  let was = c.indexes in
  c.indexes <- indexes;
  w.undo <- (fun () -> c.indexes <- was) :: w.undo

(* others may not ask it before it is on disk *)
let usable_here w index =
  w.built <- index :: w.built;
  w.after <- (fun () -> index.ready <- true) :: w.after

let add_index t w c (spec : Query.Key.spec) ~ready =
  ignore (create t w c);
  let table = Store.db w.txn (index_table c.name spec.name) in
  (* what a dropped one of this name may have left *)
  Store.clear w.txn table;
  let arrays = List.map (fun _ -> 0) spec.fields in
  save_index t w c spec ~arrays ~cut:false ~ready;
  let index = { spec; table; arrays; cut = false; ready = false; building = filling ~ready } in
  set_indexes w c (c.indexes @ [ index ]);
  if ready then usable_here w index;
  index

let drop_index t w c index =
  Store.clear w.txn index.table;
  ignore (Store.del w.txn t.meta (index_key c.name index.spec.name));
  announce t w;
  set_indexes w c (List.filter (fun i -> i != index) c.indexes)

(* Its entries stay: this is for what they do not depend on. *)
let set_spec t w c index spec =
  save_index t w c spec ~arrays:index.arrays ~cut:index.cut ~ready:(usable w index);
  let changed = { index with spec } in
  if List.memq index w.built then usable_here w changed;
  set_indexes w c (List.map (fun i -> if i == index then changed else i) c.indexes)

let set_ready t w c index =
  save_index t w c index.spec ~arrays:index.arrays ~cut:index.cut ~ready:true;
  w.after <- (fun () -> index.ready <- true) :: w.after

let knows index ~arrays ~cut = (index.cut || not cut) && (arrays = [] || List.for_all2 (fun now known -> now land lnot known = 0) arrays index.arrays)

let note w t c index ~arrays ~cut =
  if not (knows index ~arrays ~cut) then begin
    let was = (index.arrays, index.cut) in
    if arrays <> [] then index.arrays <- List.map2 ( lor ) index.arrays arrays;
    index.cut <- index.cut || cut;
    w.undo <- (fun () -> index.arrays <- fst was; index.cut <- snd was) :: w.undo;
    save_index t w c index.spec ~arrays:index.arrays ~cut:index.cut ~ready:(usable w index)
  end
