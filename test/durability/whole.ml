(* Whether a database is whole. The files are read without the engine, and then with its parts. *)

(* ---- pages -------------------------------------------------------------------------------------------------------------- *)

(* Every page of a file of LMDB is in one place, and only there: in a tree, or in the list of those that are free. *)

let u16 = String.get_uint16_le
let u32 s at = Int32.to_int (String.get_int32_le s at) land 0xffffffff
let u64 s at = Int64.to_int (String.get_int64_le s at)
let header = 24

type tree = { depth : int; branches : int; leaves : int; overflows : int; entries : int; root : int }

let tree s at =
  { depth = u16 s (at + 6); branches = u64 s (at + 8); leaves = u64 s (at + 16); overflows = u64 s (at + 24); entries = u64 s (at + 32); root = u64 s (at + 40) }

type meta = { size : int; free : tree; main : tree; last : int; id : int }

let meta s at =
  let at = at + header in
  { size = u32 s (at + 24); free = tree s (at + 24); main = tree s (at + 72); last = u64 s (at + 120); id = u64 s (at + 128) }

let check_pages file =
  let a = meta file 0 in
  let b = meta file a.size in
  let m = if a.id > b.id then a else b in
  let seen = Array.make (m.last + 1) "" in
  let take what page =
    if page < 2 || page > m.last then failwith (Printf.sprintf "%s has page %d of %d" what page m.last);
    if seen.(page) <> "" then failwith (Printf.sprintf "page %d is in %s and in %s" page seen.(page) what);
    seen.(page) <- what
  in
  let rec walk what (t : tree) node =
    let branches = ref 0 and leaves = ref 0 and overflows = ref 0 and entries = ref 0 in
    let rec go page depth =
      take what page;
      let at = page * m.size in
      if u64 file at <> page then failwith (Printf.sprintf "%s: page %d says that it is %d" what page (u64 file at));
      if u64 file (at + 8) > m.id then failwith (Printf.sprintf "%s: page %d is of transaction %d, after %d" what page (u64 file (at + 8)) m.id);
      let kind = u16 file (at + 18) land 0x0f and n = (u16 file (at + 20)) / 2 in
      let nodes = List.init n (fun k -> at + header + u16 file (at + header + (2 * k))) in
      if kind = 1 then begin
        incr branches;
        List.iter (fun at -> go (u16 file at lor (u16 file (at + 2) lsl 16) lor (u16 file (at + 4) lsl 32)) (depth + 1)) nodes
      end
      else if kind = 2 then begin
        incr leaves;
        if depth <> t.depth then failwith (what ^ ": a leaf is not as deep as the others");
        entries := !entries + n;
        List.iter
          (fun at ->
            let size = u16 file at lor (u16 file (at + 2) lsl 16) and flags = u16 file (at + 4) and key = u16 file (at + 6) in
            let data = at + 8 + ((key + 1) land lnot 1) in
            if flags land 1 = 1 then begin
              let first = u64 file data and pages = u64 file (data + 16) in
              for k = 0 to pages - 1 do take (what ^ ", overflow") (first + k) done;
              overflows := !overflows + pages;
              node ~key:(String.sub file (at + 8) key) ~flags ~data:((first * m.size) + header)
            end
            else node ~key:(String.sub file (at + 8) key) ~flags ~data;
            ignore size)
          nodes
      end
      else failwith (Printf.sprintf "%s: page %d is neither a branch nor a leaf" what page)
    in
    if t.root >= 0 then go t.root 1;
    let same name expected got = if expected <> got then failwith (Printf.sprintf "%s: %d %s, and not %d" what got name expected) in
    same "branches" t.branches !branches;
    same "leaves" t.leaves !leaves;
    same "overflow pages" t.overflows !overflows;
    same "entries" t.entries !entries
  and table ~key ~flags ~data = if flags land 2 = 2 then walk key (tree file data) (fun ~key:_ ~flags:_ ~data:_ -> ()) in
  walk "the tables" m.main table;
  walk "the free ones" m.free (fun ~key ~flags:_ ~data ->
      let by = String.get_int64_le key 0 and pages = u64 file data in
      if Int64.to_int by > m.id || (by = -1L && pages > 0) then failwith (Printf.sprintf "transaction %Ld freed something, after %d" by m.id);
      for k = 1 to pages do take (Printf.sprintf "the list of %Ld" by) (u64 file (data + (8 * k))) done);
  Array.iteri (fun page what -> if page > 1 && what = "" then failwith (Printf.sprintf "page %d is lost" page)) seen

(* ---- documents, indexes and the log --------------------------------------------------------------------------------------- *)

let has_entries txn table (index : Catalog.index) ids docs =
  let ids = if index.of_rows then Burrow_raw.Beside.Rows else ids in
  let of_one (id, doc) = let e = Entries.of_record index doc in List.map (fun key -> (key ^ id, Index.beside index.spec ids ~id e doc)) e.keys in
  List.sort compare (List.concat_map of_one docs) = List.of_seq (Store.entries_of txn table Store.everything)

let has_texts txn table spec (text : Query.Text_index.t) docs =
  let there = text.inspect (Text_writer.table txn table) in
  let has (id, doc) = Option.fold ~none:true ~some:(fun it -> there.terms it <> None) (Query.Key.text_document spec text ~id doc) in
  List.for_all has docs && there.others () = 0

let has_columns w c (spec : Query.Key.spec) = List.exists (fun (i : Check.index) -> i.spec.name = spec.name && i.wrong = []) (Check.collection w c).indexes

let check_index (w : _ Catalog.work) c (index : Catalog.index) docs =
  let table = Catalog.to_write index and spec = index.spec in
  let agrees =
    match spec with
    | { text = Some text; _ } -> has_texts w.txn table spec text docs
    | { kind = Columns; _ } -> has_columns w c spec
    | _ -> has_entries w.txn table index (Place.ids w c) docs
  in
  if not agrees then failwith (Printf.sprintf "the index %s does not agree with the documents" spec.name)

let check_collection txn catalog (c : Catalog.collection) =
  let w = Catalog.work catalog txn in
  match Catalog.table w c with
  | None -> []
  | Some records ->
    let docs = List.map (fun (key, data) -> (key, Codec.decode data)) (List.of_seq (Store.entries_of txn records Store.everything)) in
    List.iter (fun index -> check_index w c index docs) c.indexes;
    List.map snd docs

let check_log txn log =
  let before = Oplog.first log txn - 1 and last = Oplog.last log txn in
  let entries, over = Option.get (Oplog.read log txn ~after:before max_int) in
  let goes_on (a : Oplog.entry) (b : Oplog.entry) = if b.index = 0 then b.time > a.time else b.index = a.index + 1 && b.time = a.time in
  let rec go = function
    | (a : Oplog.entry) :: (b :: _ as rest) -> b.lsn = a.lsn + 1 && goes_on a b && go rest
    | [ last_one ] -> last_one.lsn = last.lsn
    | [] -> last.lsn = before
  in
  if not (go entries && over = last) then failwith "the log is not whole";
  (last.lsn, entries)

(* what is in a collection if all that the log says of it was done, and nothing else *)
let by_the_log entries (c : Catalog.collection) =
  let docs = Hashtbl.create 1000 in
  let measured id rows =
    match c.kind with
    | Series series -> Bucket.document (fst (Bucket.with_rows series id (Hashtbl.find_opt docs id) (Codec.decode rows)))
    | _ -> failwith (c.name ^ " is no time series, but the log has measurements for it")
  in
  let follow (e : Oplog.entry) =
    match e.what with
    | Inserted s | Replaced s -> Hashtbl.replace docs e.id (Codec.decode s)
    | Changed delta -> Hashtbl.replace docs e.id (Query.Delta.apply delta (Hashtbl.find docs e.id))
    | Measured rows -> Hashtbl.replace docs e.id (measured e.id rows)
    | Deleted -> Hashtbl.remove docs e.id
    | Command _ -> ()
  in
  List.iter (fun (e : Oplog.entry) -> if e.ns = c.name then follow e) entries;
  Hashtbl.fold (fun _ doc all -> doc :: all) docs []

let check_by_log entries ((c : Catalog.collection), docs) =
  let sorted docs = List.sort compare (List.map Codec.encode docs) in
  if sorted docs <> sorted (by_the_log entries c) then failwith (Printf.sprintf "%s has other documents than the log says" c.name)

(* as a query finds them: of a time series that is not its buckets *)
let shown txn catalog (c : Catalog.collection) docs =
  let w = Catalog.work catalog txn in
  match c.kind with
  | Series series -> List.concat (Reader.find w c (Unpacked.all Query.Matcher.all) ~give:(fun ?score:_ bucket -> Unpacked.documents w series bucket))
  | _ -> docs

(* The number of the last change, and the documents of each collection.
   @param logged the log goes back to the first of them *)
let check ?(logged = false) dir =
  let store = Store.open_ ~durability:No_sync dir in
  let found =
    Fun.protect ~finally:(fun () -> Store.close store) (fun () ->
        let { Write.catalog; log; _ } = Write.open_ ~bell:(Bell.make ()) store in
        Store.read store (fun txn ->
            let last, entries = check_log txn log in
            let found = List.map (fun c -> (c, check_collection txn catalog c)) (Catalog.all catalog) in
            if logged then List.iter (check_by_log entries) found;
            (last, List.map (fun ((c : Catalog.collection), docs) -> (c.name, shown txn catalog c docs)) found)))
  in
  check_pages (In_channel.with_open_bin (Filename.concat dir "data.mdb") In_channel.input_all);
  found
