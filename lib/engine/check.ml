open Query

type index = { spec : Key.spec; entries : int; multikey : bool; wrong : string list }
type t = { documents : int; unreadable : int; invalid : int; wrong : string list; indexes : index list }

let is_sound (t : t) = t.wrong = [] && List.for_all (fun (i : index) -> i.wrong = []) t.indexes
let say what n = if n = 0 then [] else [ Printf.sprintf "%s: %d" what n ]

(* What an index is asked for each document, and what is known of it after the last one. What none has asked for is of none, if [all] were there. *)
type inspector = { look : place:string -> Bson.t -> unit; result : all:bool -> index }

let of_keys (w : _ Catalog.work) c (index : Catalog.index) =
  let table = Catalog.to_read w index and ids = Entries.ids w c index and right = ref 0 and missing = ref 0 and unnoted = ref 0 in
  let is_noted (path, what) = what land lnot (Catalog.noted w index path) = 0 in
  let look ~place doc =
    match Entries.of_record index doc with
    | { keys; arrays; paths; cut } as e ->
      let beside = Index.beside index.spec ids ~id:place e doc in
      let there, gone = List.partition (fun key -> Store.get w.txn table (key ^ place) = Some beside) keys in
      right := !right + List.length there;
      missing := !missing + List.length gone;
      if not (Catalog.knows index ~arrays ~cut && List.for_all is_noted paths) then incr unnoted
    | exception Refused.Refused _ -> incr missing
  in
  let result ~all =
    let noted = if index.spec.kind = Wildcard then List.of_seq (Catalog.all_noted w index) else [] in
    let entries = Store.entries w.txn table - List.length noted and of_arrays = List.length (List.filter (fun what -> what land Wildcard.array <> 0) noted) in
    { spec = index.spec;
      (* a mongod has one for each path with arrays, too *)
      entries = entries + of_arrays;
      multikey = of_arrays > 0 || List.exists (( <> ) 0) index.arrays;
      wrong =
        say "missing entries" !missing
        @ say "entries of no document" (if all then entries - !right else 0)
        @ say "documents with an array or a long value that is not noted" !unnoted }
  in
  { look; result }

(* MongoDB counts an entry for each term of a document *)
let of_texts w (index : Catalog.index) text =
  let there = lazy (text.Text_index.inspect (Texts.table w index)) and entries = ref 0 and several = ref false and wrong = ref 0 in
  let look ~place doc =
    let there = Lazy.force there in
    match Option.map there.terms (Key.text_document index.spec text ~id:place doc) with
    | None -> ()
    | Some (Some terms) -> entries := !entries + terms; if terms > 1 then several := true
    | Some None | (exception Refused.Refused _) -> incr wrong
  in
  let result ~all =
    { spec = index.spec;
      entries = !entries;
      multikey = !several;
      wrong = say "documents that are not in it as they are" !wrong @ say "documents in it that are gone" (if all then (Lazy.force there).others () else 0) }
  in
  { look; result }

(* A block is compared with all documents that it is about at once. *)
let of_columns (w : _ Catalog.work) c (index : Catalog.index) =
  let look ~place:_ _ = () in
  let result ~all =
    let blocks = Blocks.make index.spec.columns in
    let rec go documents missing extra wrong from =
      Catalog.keep_pace w;
      let found = Store.check_blocks w.txn (Catalog.to_read w index) blocks ~documents from in
      let missing = missing + found.missing and extra = extra + found.extra and wrong = wrong + found.wrong in
      if found.over then (missing, extra, wrong) else go documents missing extra wrong (Blocks.last blocks)
    in
    let documents = Catalog.table w c in
    let missing, extra, wrong = match documents with Some documents when all -> go documents 0 0 0 "" | _ -> (0, 0, 0) in
    { spec = index.spec;
      entries = Option.fold ~none:0 ~some:(Store.entries w.txn) documents - missing + extra;
      multikey = false;
      wrong = say "documents that are not in it" missing @ say "documents in it that are gone" extra @ say "documents that are not in it as they are" wrong }
  in
  { look; result }

(* A damaged one is not asked any more. *)
let until_damaged { look; result } =
  let damaged = ref false in
  let attempt f = if not !damaged then try f () with Store.Damaged -> damaged := true in
  let result ~all =
    let found = ref (result ~all:false) in
    if all then attempt (fun () -> found := result ~all);
    if !damaged then { !found with wrong = "a part of it cannot be read, for the file is damaged" :: !found.wrong } else !found
  in
  { look = (fun ~place doc -> attempt (fun () -> look ~place doc)); result }

let inspector w c (index : Catalog.index) =
  until_damaged
    (match index.spec with
     | { kind = Columns; _ } -> of_columns w c index
     | { text = Some text; _ } -> of_texts w index text
     | { text = None; _ } -> of_keys w c index)

let collection (w : _ Catalog.work) (c : Catalog.collection) =
  let inspectors = List.map (inspector w c) (List.filter (Catalog.usable w) c.indexes) in
  let documents = ref 0 and unreadable = ref 0 and invalid = ref 0 and misplaced = ref 0 in
  let by_id = Place.by_id w c and fits doc = Option.fold ~none:true ~some:(fun v -> Validation.judge v doc = Fits) c.validation in
  let one (place, bytes) =
    if !documents mod 256 = 0 then Catalog.keep_pace w;
    incr documents;
    match Codec.decode bytes with
    | doc ->
      if by_id && Index.id ?collation:c.collation (Option.value ~default:Bson.Null (Bson.get doc "_id")) <> place then incr misplaced;
      if not (fits doc) then incr invalid;
      List.iter (fun { look; _ } -> look ~place doc) inspectors
    | exception Codec.Malformed _ -> incr unreadable
  in
  (* nobody gets to those that are behind a damaged page *)
  let all records =
    match Seq.iter one (Store.entries_of w.txn records Store.everything) with
    | () -> true
    | exception Store.Damaged -> unreadable := !unreadable + Int.max 1 (Store.entries w.txn records - !documents); false
  in
  let all = Option.fold ~none:true ~some:all (Catalog.table w c) in
  { documents = !documents;
    unreadable = !unreadable;
    invalid = !invalid;
    wrong = say "documents that cannot be read" !unreadable @ say "documents that do not lie where their _id says" !misplaced;
    indexes = List.map (fun { result; _ } -> result ~all) inspectors }
