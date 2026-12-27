type table = Store.db

type index = {
  spec : Query.Key.spec;
  shown : Query.Key.spec;
  of_rows : bool;
  table : table;
  number : int;
  made : int;
  mutable arrays : int list;
  mutable cut : bool;
  mutable ready : bool;
  mutable building : Filling.t option;
  blocks : Blocks.t Lazy.t option;
}

type collection = {
  name : string;
  mutable records : Store.db option;
  mutable number : int;
  mutable listed : bool;
  mutable life : int;
  mutable long_ids : bool;
  mutable indexes : index list;
  mutable collation : Query.Collation.t option;
  mutable validation : Validation.t option;
  mutable kind : Kind.t;
  mutable images : bool;
  mutable storage : Bson.t option;
  mutable uuid : string;
  live : Live.t;
  bell : Bell.t;
  logged : int Atomic.t;
  still : collection option Atomic.t;
  since : int;
}

module Names = Map.Make (String)
module Numbers = Map.Make (Int)

(* That of a draft: it reads each collection when it is asked for, and gives numbers to tables that no other can have. *)
type own = { draft : [ `W ] Store.txn; mutable given : int }

type t = {
  meta : Store.db;
  bell : Bell.t;
  collections : collection Names.t Atomic.t; (* looking up one takes no lock: the map is replaced, never changed *)
  mutable tables : Store.db Numbers.t; (* all that have had documents since this was opened *)
  generation : string Atomic.t;
  own : own option;
  still : t option Atomic.t; (* what those have who only read *)
  since : int; (* of such a one, the number of the change after which it is so *)
}

type hint = { on : string; index : string; min : Bson.t option; max : Bson.t option; collation : Query.Collation.t option }
type late = { enter : Bson.t -> unit; pack : unit -> unit }
type guard = { document : collection -> string -> unit; value : collection -> index -> string -> unit }

type +'m work = {
  txn : 'm Store.txn;
  catalog : t;
  mutable created : (collection * Store.db) list;
  mutable gone : (collection * [ `Dropped | `Replaced ]) list;
  mutable kinds : (collection * Kind.t) list;
  mutable built : index list;
  mutable late : (collection * late) list;
  mutable log : Oplog.added;
  mutable touched : (collection * Live.written list option) list;
  mutable kept : int;
  mutable texts : Text_writer.t;
  mutable undo : (unit -> unit) list;
  mutable after : (unit -> unit) list;
  mutable pace : (unit -> unit) option;
  mutable effort : Effort.t option;
  mutable hint : hint option;
  mutable clash : (Query.Key.spec * Bson.t list) option;
  mutable invalid : Bson.t option;
  mutable misfit : (Bson.t -> unit) option;
  mutable unchecked : bool;
  mutable verbatim : bool;
  mutable guard : guard option;
  mutable written : int;
  mutable gathered : (index * Filling.t) list;
  mutable columns : (index * Store.db) list;
  mutable notes : int;
  mutable altered : collection list;
}
  constraint 'm = [< `R | `W ]

let work catalog ?(log = Oplog.nothing) ?pace ?effort ?hint txn =
  { txn; catalog; created = []; gone = []; kinds = []; built = []; late = []; log; touched = []; kept = 0; texts = Text_writer.none; undo = []; after = [];
    pace; effort; hint; clash = None; invalid = None; misfit = None; unchecked = false; verbatim = false; guard = None; written = 0;
    gathered = []; columns = []; notes = 0; altered = [] }

let claim w c key = match w.guard with None -> () | Some guard -> guard.document c key
let claim_value w c index key = match w.guard with None -> () | Some guard -> guard.value c index key

(* ---- what has changed -------------------------------------------------------------------------------- *)

(* What more documents have become is found out from the two states then, which takes no memory. *)
let most_kept = 1000

let touch w c changes =
  w.touched <- (match w.touched with [] -> [ (c, changes) ] | (last, _) :: rest when last == c -> (c, changes) :: rest | all -> (c, changes) :: List.remove_assq c all)

let nothing_yet c = if Live.is_observed c.live then Some [] else None
let is_about w c = if not (List.mem_assq c w.touched) then touch w c (nothing_yet c)
let changed_much w c = touch w c None

let kind w c = match w.kinds with [] -> c.kind | changed -> Option.value ~default:c.kind (List.assq_opt c changed)
let series w c = match kind w c with Series series -> Some series | Ordinary | View _ | Capped _ | Clustered _ -> None

(* Of a time series these are its buckets, which are nothing to those who observe it. *)
let changed w c what =
  match w.touched with
  | (last, None) :: _ when last == c -> ()
  | _ when series w c <> None -> changed_much w c
  | all -> (
    match Option.value ~default:(nothing_yet c) (List.assq_opt c all) with
    | Some changes when w.kept < most_kept ->
      w.kept <- w.kept + 1;
      touch w c (Some (what () :: changes))
    | _ -> touch w c None)


let write_texts w =
  if w.texts != Text_writer.none then begin
    Text_writer.write w.texts;
    w.texts <- Text_writer.none
  end

(* whoever has their turn meanwhile can have ended it *)
let keep_pace w = match w.pace with Some pace -> pace (); if Store.is_over w.txn then invalid_arg "Engine: this transaction is over" | None -> ()
let usable w index = index.ready || List.memq index w.built

let accompanied w ?pace ?effort ?hint f =
  let set pace effort hint = w.pace <- pace; w.effort <- effort; w.hint <- hint in
  let { pace = pace_before; effort = effort_before; hint = hint_before; _ } = w in
  set pace effort hint;
  Fun.protect (fun () -> f w) ~finally:(fun () -> set pace_before effort_before hint_before)

(* what it reads and writes for that is nothing that anybody has asked for *)
let pack w =
  let late = w.late in
  w.late <- [];
  List.iter (fun (_, late) -> accompanied w (fun _ -> late.pack ())) late

let gathered w index =
  match List.assq_opt index w.gathered with
  | Some entries -> entries
  | None -> let entries = Filling.create () in w.gathered <- (index, entries) :: w.gathered; entries

let put_down ?(only = Fun.const true) w =
  let now, later = List.partition (fun (index, _) -> only index) w.gathered in
  w.written <- 0;
  w.gathered <- later;
  List.iter (fun (index, entries) -> Store.put_down w.txn index.table entries) now

let settle w =
  pack w;
  put_down w

let to_write index = index.table

let is_same_table (index : index) ((other : index), _) = other.number = index.number
let is_settled w index = not (List.exists (is_same_table index) w.gathered)

let to_read w index =
  if not (is_settled w index) then invalid_arg "Catalog: an index is read that is not settled";
  index.table

let index_named c name = List.find_opt (fun i -> String.equal i.spec.name name) c.indexes
let has w c (index : index) = List.exists (fun (i : index) -> i.number = index.number && i.made = index.made && usable w i) c.indexes

(* what it is in memory is still what it was before this transaction, which has to be so for the readers *)
let refuse_gone w c =
  if List.mem_assq c w.gone then
    Query.Refused.refuse 263 "%s was dropped in this transaction or gave its name to another collection, and only the next one can use the name again" c.name

let table w c =
  (match w.gone with [] -> () | _ -> refuse_gone w c);
  match c.records with Some _ as r -> r | None -> List.assq_opt c w.created

let is_there w c = match List.assq_opt c w.gone with Some how -> how = `Replaced | None -> c.listed || List.mem_assq c w.created

exception Other_format = Store.Other_format

(* ---- on disk ------------------------------------------------------------------------------------

   One table says what there is: "c" 0 collection, "i" 0 collection 0 index, and "n" 0 collection for one that is counted. The
   documents and the entries of indexes lie in tables that only have numbers. So a collection takes them along to another name, and
   those of one that is dropped are there for the next: LMDB opens so many and no more as long as the database is open. *)

let format = "7"
let collection_key name = "c\000" ^ name
(* the whole name is in the record, too *)
let index_key coll name = "i\000" ^ coll ^ "\000" ^ Index.shorten name
let tally_key name = "n\000" ^ name
let documents_table number = "documents:" ^ string_of_int number
let entries_table number = "entries:" ^ string_of_int number
let number_in doc = Option.value ~default:0 (Bson.get_int doc "table")

let generation meta txn = Option.value ~default:"" (Store.get txn meta "generation")
let fresh t txn = String.equal (generation t.meta txn) (Atomic.get t.generation)

let next t w = 1 + Option.value ~default:0 (int_of_string_opt (generation t.meta w.txn))

(* Any change here: other processes compare the number, and so do readers in other domains, for whom it must not be ahead of
   what is in memory. *)
let announce t w =
  let next = string_of_int (next t w) in
  Store.put w.txn t.meta "generation" next;
  w.after <- (fun () -> Atomic.set t.generation next) :: w.after

let is_still (c : collection) = c.since >= 0

let alter t w c =
  if is_still c then invalid_arg (Printf.sprintf "%s is as it was in a snapshot, and can only be read" c.name);
  announce t w;
  if not (List.memq c w.altered) then w.altered <- c :: w.altered

(* [c] as it is in this transaction, or under another name *)
let save_collection t w ?name c =
  let own = [ ("table", Bson.Int c.number); ("longIds", Bool c.long_ids); ("uuid", Binary { subtype = 4; data = c.uuid }) ] in
  let options = Bson.fields (Create_options.all ?collation:c.collation ?storage:c.storage (kind w c) ~images:c.images c.validation) in
  Store.put w.txn t.meta (collection_key (Option.value ~default:c.name name)) (Codec.encode (Bson.doc (own @ options)));
  alter t w c

let save_index t w c index ~ready =
  let flags = [ ("arrays", Bson.Array (List.map Bson.int index.arrays)); ("cut", Bool index.cut); ("ready", Bool ready); ("made", Int index.made) ] in
  let doc = Bson.doc [ ("spec", Bson.doc (Query.Key.description index.shown)); ("table", Int index.number); ("flags", Bson.doc flags) ] in
  Store.put w.txn t.meta (index_key c.name index.shown.name) (Codec.encode doc);
  alter t w c

(* ---- collections ----------------------------------------------------------------------------------- *)

(* random, of version 4 *)
let new_uuid () =
  let bytes = Bytes.init 16 (fun _ -> Char.chr (int_of_float (Query.Id.random () *. 256.))) in
  let mark i ~keep bits = Bytes.set_uint8 bytes i (Bytes.get_uint8 bytes i land keep lor bits) in
  mark 6 ~keep:0x0f 0x40;
  mark 8 ~keep:0x3f 0x80;
  Bytes.unsafe_to_string bytes

let for_readers (c : collection) ~since =
  { c with indexes = List.map (fun (i : index) -> { i with building = None }) c.indexes; since; still = Atomic.make None }

let nothing ?uuid t name =
  let c =
    { name; records = None; number = 0; listed = false; life = 0; long_ids = false; indexes = []; collation = None; validation = None; kind = Kind.ordinary;
      images = false; storage = None; uuid = (match uuid with Some uuid -> uuid | None -> new_uuid ()); live = Live.create (); bell = Bell.make ~above:t.bell (); logged = Atomic.make 0;
      still = Atomic.make None; since = -1 }
  in
  if Option.is_none t.own then Atomic.set c.still (Some (for_readers c ~since:0));
  c

let forget c =
  if c.listed then c.life <- c.life + 1;
  c.listed <- false;
  c.records <- None;
  c.indexes <- [];
  c.collation <- None;
  c.validation <- None;
  c.kind <- Kind.ordinary;
  c.images <- false;
  c.storage <- None;
  c.uuid <- new_uuid ();
  c.long_ids <- false

(* those of a time series are indexes of its buckets, or of the rows in them *)
let laid_out kind shown =
  match kind with
  | Kind.Series series -> let spec = Bucket_query.index series shown in (spec, Measured.is_one spec)
  | Ordinary | View _ | Capped _ | Clustered _ -> (shown, false)

let empty_arrays (spec : Query.Key.spec) ~of_rows = if of_rows then Measured.arrays spec else List.map (fun _ -> 0) spec.fields
let know t number table = t.tables <- Numbers.add number table t.tables

let lies t txn c =
  let its_table data = let doc = Codec.decode data in if Kind.is_series (Kind.of_options doc) then None else Numbers.find_opt (number_in doc) t.tables in
  Option.bind (Store.get txn t.meta (collection_key c.name)) its_table

let filling ~ready = if ready then None else Some (Filling.create ())
let blocks (spec : Query.Key.spec) = if spec.kind = Columns then Some (lazy (Blocks.make spec.columns)) else None

(* What has to be there, for it was written together with what leads to it. *)
let there = function Some v -> v | None -> raise Store.Damaged

let flag doc name = Bson.get_bool doc name = Some true
let below prefix : Store.range = { lo = prefix ^ "\000"; hi = Some (prefix ^ "\001") }
let under t txn prefix = Store.entries_of txn t.meta (below prefix)

(* A database can have thousands of collections, and all of them are read whenever it is opened. *)
let decoded t txn prefix =
  let scan, close = Store.walk txn t.meta (below prefix) in
  let rec go all = if Scan.at_end scan then List.rev all else go (List.rev_append (List.map (fun raw -> (Raw.key raw, Raw.decode raw)) (Scan.next scan None ~most:64)) all) in
  Fun.protect ~finally:close (fun () -> go [])

let uuid_in doc = match Bson.get doc "uuid" with Some (Bson.Binary { data; _ }) -> Some data | _ -> None
let name_in key = String.sub key 2 (String.length key - 2)

let read_index txn kind doc =
  let part name = Option.value ~default:Bson.Null (Bson.get doc name) and number = number_in doc in
  let shown = Query.Key.of_description ~stored:true ~of_series:(Kind.is_series kind) (part "spec") and flags = part "flags" in
  let table = there (Store.existing txn (entries_table number)) and spec, of_rows = laid_out kind shown in
  let arrays = List.map (function Bson.Int n -> n | _ -> -1) (there (Bson.get_list flags "arrays")) and ready = flag flags "ready" in
  if List.compare_lengths arrays spec.fields <> 0 then raise Store.Damaged;
  let made = Option.value ~default:0 (Bson.get_int flags "made") in
  { spec; shown; of_rows; table; number; made; arrays; cut = flag flags "cut"; ready; building = filling ~ready; blocks = blocks spec }

(* [c] as it is in the file, which says this of it *)
let read t txn c doc ~indexes =
  let table = there (Store.existing txn (documents_table (number_in doc))) in
  let uuid = Option.value ~default:c.uuid (uuid_in doc) in
  (* somebody else can have dropped it and made it again *)
  if c.listed && uuid <> c.uuid then c.life <- c.life + 1;
  c.uuid <- uuid;
  c.number <- number_in doc;
  c.records <- Some table;
  know t c.number table;
  c.long_ids <- flag doc "longIds";
  c.collation <- Create_options.collation doc;
  c.validation <- Option.map (Validation.collated c.collation) (Validation.stored doc);
  c.kind <- Kind.of_options doc;
  c.images <- Create_options.has_images doc;
  c.storage <- Create_options.storage doc;
  c.indexes <- List.map (read_index txn c.kind) indexes;
  c.listed <- true

(* An index that is still being built is nothing to a draft: when it is brought where all are, its documents get the entries of those that there are then. *)
let read_own t c { draft; _ } =
  let indexes () = List.map snd (decoded t draft ("i\000" ^ c.name)) in
  Option.iter (fun data -> read t draft c (Codec.decode data) ~indexes:(indexes ())) (Store.get draft t.meta (collection_key c.name));
  c.indexes <- List.filter (fun i -> i.ready) c.indexes

let rec the_one ?uuid t name =
  let known = Atomic.get t.collections in
  match Names.find_opt name known with
  | Some c -> c
  | None when t.since >= 0 -> for_readers (nothing t name) ~since:0
  | None ->
    let c = nothing ?uuid t name in
    Option.iter (read_own t c) t.own;
    if Atomic.compare_and_set t.collections known (Names.add name c known) then c else the_one t name

let collection t name = the_one t name

let passing t name = nothing t name

let known t name = if Option.is_none t.own then Names.find_opt name (Atomic.get t.collections) else Some (collection t name)
let existing t name = Option.bind (known t name) (fun c -> if c.listed then Some c else None)
let find w name = Option.bind (known w.catalog name) (fun c -> if is_there w c then Some c else None)

let asked t = List.map snd (Names.bindings (Atomic.get t.collections))

let named t =
  Option.iter (fun { draft; _ } -> Seq.iter (fun (key, _) -> ignore (collection t (name_in key))) (under t draft "c")) t.own;
  asked t

let all t = List.filter (fun c -> c.listed) (named t)

let still t = Option.value ~default:t (Atomic.get t.still)

(* for those who only read, with the listed ones *)
let show_in all t collections =
  let since = (still t).since + 1 in
  let one all (c : collection) =
    let it = for_readers c ~since in
    Atomic.set c.still (Some it);
    if c.listed then Names.add c.name it all else Names.remove c.name all
  in
  let all = List.fold_left one all collections in
  Atomic.set t.still (Some { t with collections = Atomic.make all; since })

let show t collections = show_in (Atomic.get (still t).collections) t collections

let seen t (c : collection) =
  if t.since < 0 then if is_still c then collection t c.name else c
  else
    (* it can become another one in this very moment *)
    match Atomic.get c.still with Some still when still.since <= t.since -> still | _ -> collection t c.name

let at_rest (c : collection) = Option.value ~default:c (Atomic.get c.still)

let load t txn =
  let indexes = Hashtbl.create 64 in
  let of_collection (key, doc) = Hashtbl.add indexes (String.sub key 2 (String.index_from key 2 '\000' - 2)) doc in
  List.iter of_collection (List.rev (decoded t txn "i"));
  let one there (key, doc) =
    let c = the_one ?uuid:(uuid_in doc) t (name_in key) in
    read t txn c doc ~indexes:(Hashtbl.find_all indexes c.name);
    Names.add c.name c there
  in
  let there = List.fold_left one Names.empty (decoded t txn "c") in
  Names.iter (fun name c -> if not (Names.mem name there) then forget c) (Atomic.get t.collections);
  Atomic.set t.generation (generation t.meta txn);
  show_in Names.empty t (asked t)

let reload = load

let refuse_format store what =
  Store.refuse_format store
    (Printf.sprintf "%s, and this Burrow reads format %s. Let the version that wrote it serve the directory with burrow --dbpath, and bring the documents over with \
       mongodump and mongorestore" what format)

let make txn =
  let meta = Store.db txn "meta" in
  if Store.entries txn meta = 0 then Store.put txn meta "format" format

(* one that writers change *)
let changing ~meta ~bell own =
  { meta; bell; collections = Atomic.make Names.empty; tables = Numbers.empty; generation = Atomic.make ""; own; still = Atomic.make None; since = -1 }

let open_ ~bell store txn =
  let opened meta =
    match Store.get txn meta "format" with
    | Some f when f = format ->
      let t = changing ~meta ~bell None in
      load t txn;
      Some t
    | Some f -> refuse_format store ("has format " ^ f)
    | None when Store.entries txn meta = 0 -> None
    | None -> refuse_format store "is from before Burrow 0.1"
  in
  Option.bind (Store.existing txn "meta") opened

(* the tables of others have small numbers, for each takes the first that is free *)
let first_own = 1_000_000_000

let of_draft draft = changing ~meta:(there (Store.existing draft "meta")) ~bell:(Bell.make ()) (Some { draft; given = first_own })

let is_own c = c.number >= first_own || not c.listed
let numbered t number = Numbers.find_opt number t.tables
let is_same t a b = String.equal (generation t.meta a) (generation t.meta b)

(* What has become of it since is not in there: whether there are arrays, say. *)
let definition t txn name =
  let without flags doc = Bson.Document (List.filter (fun (name, _) -> not (List.mem name flags)) (Bson.fields doc)) in
  let index (_, data) = without [ "flags" ] (Codec.decode data) in
  let of_ data = Bson.Array (without [ "longIds" ] (Codec.decode data) :: List.map index (List.of_seq (under t txn ("i\000" ^ name)))) in
  Option.map of_ (Store.get txn t.meta (collection_key name))

(* The first number that none has, given those of one collection. What this transaction drops has its own still: the tables are free when it is over. *)
let first_free t w numbers =
  let add taken c = List.rev_append (numbers c) taken in
  let created = List.fold_left (fun taken (c, _) -> add taken c) [] w.created in
  let taken = Names.fold (fun _ c taken -> if c.listed then add taken c else taken) (Atomic.get t.collections) created in
  (* of n, it is n + 1 at most *)
  let there = Bytes.make (List.length taken + 2) '\000' in
  List.iter (fun n -> if n > 0 && n < Bytes.length there then Bytes.set there n '\001') taken;
  Bytes.index_from there 1 '\000'

let another t w numbers = match t.own with Some own -> own.given <- own.given + 1; own.given | None -> first_free t w numbers

let create t w c =
  match table w c with
  | Some table -> table
  | None ->
    c.number <- another t w (fun c -> [ c.number ]);
    let table = Store.db w.txn (documents_table c.number) in
    w.created <- (c, table) :: w.created;
    save_collection t w c;
    let after () =
      know t c.number table;
      c.records <- Some table;
      c.listed <- true
    in
    w.after <- after :: w.after;
    table

let clear_index w index =
  w.texts <- Text_writer.without w.texts index.table;
  w.columns <- List.filter (fun it -> not (is_same_table index it)) w.columns;
  Store.clear w.txn index.table

(* its table and those of its indexes are another's then, or empty *)
let strike t w c =
  List.iter (fun i -> ignore (Store.del w.txn t.meta (index_key c.name i.spec.name))) c.indexes;
  ignore (Store.del w.txn t.meta (collection_key c.name));
  ignore (Store.del w.txn t.meta (tally_key c.name));
  alter t w c;
  w.gone <- (c, `Dropped) :: w.gone;
  w.after <- (fun () -> forget c) :: w.after

let drop t w c =
  settle w;
  Option.iter (Store.clear w.txn) (table w c);
  List.iter (clear_index w) c.indexes;
  strike t w c

(* The indexes are usable, and [into] is not listed, or dropped in the same transaction. *)
let rename t w c into =
  pack w;
  if is_there w into then refuse_gone w into;
  let table = create t w c and kind = kind w c in
  let { number; long_ids; collation; validation; images; storage; uuid; indexes; _ } = c in
  Option.iter (Store.put w.txn t.meta (tally_key into.name)) (Store.get w.txn t.meta (tally_key c.name));
  save_collection t w ~name:into.name c;
  List.iter (save_index t w into ~ready:true) indexes;
  strike t w c;
  alter t w into;
  w.created <- (into, table) :: w.created;
  w.gone <- (into, `Replaced) :: w.gone;
  let after () =
    into.records <- Some table;
    into.number <- number;
    into.long_ids <- long_ids;
    into.collation <- collation;
    into.validation <- validation;
    into.kind <- kind;
    into.images <- images;
    into.storage <- storage;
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

let set_validation t w (c : collection) v =
  let now = Option.map (Validation.collated c.collation) v in
  Option.iter Validation.check now;
  set t w c ~was:c.validation ~now (fun v -> c.validation <- v)

let set_images t w c images = set t w c ~was:c.images ~now:images (fun images -> c.images <- images)
let set_storage t w c engine = set t w c ~was:c.storage ~now:engine (fun engine -> c.storage <- engine)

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
  | Some s -> { next = Store.number s; bytes = Store.number ~at:8 s }
  | None -> { next = 1; bytes = 0 }

let set_tally t w c { next; bytes } =
  Store.put w.txn t.meta (tally_key c.name) (Store.numbered next ^ Store.numbered bytes)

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

let add_index t w c shown ~ready =
  ignore (create t w c);
  let number = another t w (fun c -> List.map (fun (i : index) -> i.number) c.indexes) in
  let table = Store.db w.txn (entries_table number) and spec, of_rows = laid_out (kind w c) shown in
  let index =
    { spec; shown; of_rows; table; number; made = next t w; arrays = empty_arrays spec ~of_rows; cut = false; ready = false; building = filling ~ready;
      blocks = blocks spec }
  in
  save_index t w c index ~ready;
  set_indexes w c (c.indexes @ [ index ]);
  if ready then usable_here w index;
  index

let empty_index t w c index =
  settle w;
  clear_index w index;
  let empty = { index with made = next t w; arrays = empty_arrays index.spec ~of_rows:index.of_rows; cut = false; ready = false } in
  save_index t w c empty ~ready:true;
  set_indexes w c (List.map (fun i -> if i == index then empty else i) c.indexes);
  usable_here w empty;
  empty

let drop_index t w c index =
  settle w;
  clear_index w index;
  ignore (Store.del w.txn t.meta (index_key c.name index.spec.name));
  alter t w c;
  set_indexes w c (List.filter (fun i -> i != index) c.indexes)

(* Its entries stay: this is for what they do not depend on. *)
let set_spec t w c index shown =
  settle w;
  let changed = { index with spec = fst (laid_out (kind w c) shown); shown } in
  save_index t w c changed ~ready:(usable w index);
  if List.memq index w.built then usable_here w changed;
  set_indexes w c (List.map (fun i -> if i == index then changed else i) c.indexes)

let set_ready t w c index =
  save_index t w c index ~ready:true;
  w.after <- (fun () -> index.ready <- true) :: w.after

(* What is noted of a path lies in the table of the index. So it is there or not as the entries are, whatever becomes of the transaction. *)
let key_of_path path = Index.shorten (Query.Key.note path)
let noted w index path = match Store.get w.txn index.table (key_of_path path) with Some s when s <> "" -> Char.code s.[0] | _ -> 0
let all_noted w index =
  let markers = Store.entries_of w.txn index.table { lo = ""; hi = Some Query.Key.first_key } in
  Seq.map (fun (_, s) -> if s = "" then 0 else Char.code s.[0]) markers

let note_path w index (path, what) =
  let known = noted w index path in
  if known lor what <> known then Store.put w.txn index.table (key_of_path path) (String.make 1 (Char.chr (known lor what)))

let on_path w index view =
  Option.map (fun (spec, arrays, cut) -> { index with spec; arrays; cut }) (Query.Key.on_path index.spec ~known:(noted w index) view)

let knows index ~arrays ~cut = (index.cut || not cut) && (arrays = [] || List.for_all2 (fun now known -> now land lnot known = 0) arrays index.arrays)

let note w t c index ~arrays ~cut =
  if not (knows index ~arrays ~cut) then begin
    let was = (index.arrays, index.cut) in
    if arrays <> [] then index.arrays <- List.map2 ( lor ) index.arrays arrays;
    index.cut <- index.cut || cut;
    w.undo <- (fun () -> index.arrays <- fst was; index.cut <- snd was) :: w.undo;
    save_index t w c index ~ready:(usable w index)
  end

(* ---- indexes of columns --------------------------------------------------------------------------------- *)

let note_document w c index ~id what =
  Store.put w.txn index.table (Blocks.noted id) what;
  w.notes <- w.notes + 1;
  if not (List.exists (is_same_table index) w.columns) then Option.iter (fun documents -> w.columns <- (index, documents) :: w.columns) (table w c)

(* Whoever reads the columns has to look at each note as well. A block is written anew whenever some of them go into it, which pays if they are several. *)
let some_notes = ref 1024
let most_notes w documents = !some_notes + (Store.entries w.txn documents / 128)

let pack_some w index blocks ~documents =
  let most = most_notes w documents in
  Store.notes w.txn index.table > most && Store.pack w.txn index.table blocks ~most

(* A draft's own table is thrown away. Of one that is being built older blocks can still come, which must not count more than these notes. *)
let pack_columns w =
  let pack (index, documents) =
    match index.blocks with
    | Some blocks when usable w index -> while pack_some w index (Lazy.force blocks) ~documents do () done
    | _ -> ()
  in
  if w.notes > 0 then begin
    let noted = w.columns in
    w.columns <- [];
    w.notes <- 0;
    if Option.is_none w.catalog.own then List.iter pack noted
  end
