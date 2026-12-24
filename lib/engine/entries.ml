open Query

type work = [ `W ] Catalog.work

let duplicate (w : work) (spec : Key.spec) key =
  w.clash <- Some (spec, key);
  Key.duplicate spec key

let with_key (w : work) index key = Seq.map Place.of_entry (Store.entries_of w.txn (Catalog.to_read w index) (Plan.point key))

let check_alone (w : work) c (index : Catalog.index) ~id doc =
  List.iter (fun key ->
      if Seq.exists (fun other -> not (String.equal other id)) (with_key w index key) then
        duplicate w index.spec (Key.values index.spec doc ~of_key:(fun k -> String.equal (Index.shorten k) key));
      Catalog.claim_value w c index key)

let note catalog (w : work) c index (e : Index.entries) =
  Catalog.note w catalog c index ~arrays:e.arrays ~cut:e.cut;
  List.iter (Catalog.note_path w index) e.paths

let enter (w : work) index ~id ~beside key = Store.put w.txn (Catalog.to_write index) (key ^ id) beside
let leave (w : work) index ~id key = ignore (Store.del w.txn (Catalog.to_write index) (key ^ id))

(* ---- of a document that is written ---------------------------------------------------------------------- *)

type move =
  | Waiting of Catalog.index * Filling.t  (** they are in there already *)
  | Found of found

(* [again]: they are there already, and something else is to stand beside them *)
and found = {
  index : Catalog.index;
  now : Index.entries;
  lost : string list;
  gained : string list;
  again : string list;
  beside : string;
  texts : Texts.change option;
}

type t = move list

let none = []

(* After a few documents there will be more, and then their entries wait for each other. But whether a key is in a unique index
   has to be known before the next document, and an index that is being built hears of each by itself. Texts wait elsewhere. *)
let waits (w : work) (index : Catalog.index) = w.written >= 8 && index.building = None && index.spec.text = None && not (Key.guards index.spec)
let most_bytes = 16 lsl 20

let forget = List.iter (function Waiting (_, entries) -> Filling.back entries | Found _ -> ())

let of_new (w : work) (c : Catalog.collection) ~check ~id doc ~encoded =
  let ids = Place.ids w c in
  let taken index = if waits w index then Some (Catalog.gathered w index) else None in
  let one moves (index : Catalog.index) =
    match taken index with
    | Some entries when Filling.take_new entries index.spec ids ~id encoded -> Waiting (index, entries) :: moves
    | _ -> (
      match
        let doc = Lazy.force doc in
        let now = Index.entries index.spec doc and texts = Texts.of_change index ~id ~after:doc () in
        if check && Key.guards index.spec then check_alone w c index ~id doc now.keys;
        (now, Index.beside index.spec ids ~id now doc, texts)
      with
      | now, beside, texts -> Found { index; now; lost = []; gained = now.keys; again = []; beside; texts } :: moves
      | exception e -> forget moves; raise e)
  in
  List.fold_left one [] c.indexes

let of_change (w : work) (c : Catalog.collection) ~check ~id ?before ?after () =
  let ids = Place.ids w c in
  let touches = match (before, after) with Some a, Some b -> Key.touches a b | _ -> Fun.const true in
  let one ({ spec; _ } as index : Catalog.index) =
    let old, now = Index.change spec before after in
    let gained = Key.minus now.keys old.keys and beside e = Option.fold ~none:"" ~some:(Index.beside spec ids ~id e) in
    if check && Key.guards spec then Option.iter (fun doc -> check_alone w c index ~id doc gained) after;
    let own = beside now after in
    let again =
      match (before, after) with
      | Some _, Some doc when (spec.kind = Wildcard || List.compare_lengths gained now.keys <> 0) && not (String.equal (beside old before) own) -> Key.minus (Index.entries spec doc).keys gained
      | _ -> []
    in
    Found { index; now; lost = Key.minus old.keys now.keys; gained; again; beside = own; texts = Texts.of_change index ~id ?before ?after () }
  in
  List.filter_map (fun (index : Catalog.index) -> if touches index.spec then Some (one index) else None) c.indexes

let guarded moves =
  let one = function Found { index; gained; _ } when Key.guards index.spec -> List.map (fun key -> (index, key)) gained | Found _ | Waiting _ -> [] in
  List.concat_map one moves

let write_one catalog (w : work) c ~id = function
  | Waiting (index, entries) ->
    let arrays = Filling.arrays entries (List.length index.spec.fields) in
    if arrays <> [] then Catalog.note w catalog c index ~arrays ~cut:false
  | Found { index; now; lost; gained; again; beside; texts } ->
    Option.iter (fun filling -> Filling.leave_out filling id) index.building;
    note catalog w c index now;
    Option.iter (Texts.write w index ~id) texts;
    if waits w index then begin
      let entries = Catalog.gathered w index in
      List.iter (fun key -> Filling.lose entries ~key ~id) lost;
      List.iter (fun key -> Filling.add entries ~key ~id ~beside) (gained @ again)
    end
    else begin
      List.iter (leave w index ~id) lost;
      List.iter (enter w index ~id ~beside) (gained @ again)
    end

let entered = function Waiting (_, entries) -> Filling.taken entries | Found { gained; _ } -> List.length gained
let left = function Waiting _ -> 0 | Found { lost; _ } -> List.length lost
let sum of_ moves = List.fold_left (fun n move -> n + of_ move) 0 moves

let write catalog (w : work) c ~id moves =
  List.iter (write_one catalog w c ~id) moves;
  Option.iter (fun effort -> Effort.write effort ~entered:(sum entered moves) ~left:(sum left moves)) w.effort;
  w.written <- w.written + 1;
  if List.exists (fun (_, entries) -> Filling.bytes entries > most_bytes) w.gathered then Catalog.settle w

(* ---- of documents that are there ---------------------------------------------------------------------------- *)

let enter_all catalog (w : work) c (index : Catalog.index) (id, doc, (e : Index.entries)) =
  if Key.is_unique index.spec then check_alone w c index ~id doc e.keys;
  note catalog w c index e;
  List.iter (enter w index ~id ~beside:(Index.beside index.spec (Place.ids w c) ~id e doc)) e.keys;
  Texts.enter w index ~id doc

(* what an index reads of a document, and its _id, of which it says which one it is *)
let decode spec = Raw.decode ?only:(Option.map (List.cons "_id") (Key.reads spec))

(* what one index has of a document *)
let of_raw (index : Catalog.index) =
  let decode = decode index.spec in
  fun raw -> let doc = decode raw in (Raw.key raw, doc, Index.entries index.spec doc)

let enter_again catalog (w : work) c index id =
  let raw = Option.bind (Catalog.table w c) (fun records -> Store.find w.txn records id) in
  Option.iter (fun raw -> enter_all catalog w c index (of_raw index raw)) raw

let has_twice (w : work) c (index : Catalog.index) ~key ~id =
  let doc = Raw.decode (Option.get (Store.find w.txn (Option.get (Catalog.table w c)) id)) in
  duplicate w index.spec (Key.values index.spec doc ~of_key:(fun k -> String.equal (Index.shorten k) key))

(* All the words of a document take much longer than what other indexes have of it. *)
let most_text = 1024 * 1024

let fill catalog (w : work) c (index : Catalog.index) ~from ~most =
  match Catalog.table w c with
  | None -> None
  | Some records ->
    let scan, close = Store.walk w.txn records { lo = from; hi = None } and read = of_raw index in
    let at_once, bytes = if Option.is_some index.spec.text then (50, most_text) else (most, max_int) in
    (* where the documents lie, so nothing is written before all are read *)
    let rec batches left bytes =
      if left <= 0 || bytes <= 0 || Scan.at_end scan then []
      else
        let raws = Scan.next scan None ~most:(Int.min left at_once) in
        let bytes = List.fold_left (fun bytes (raw : Raw.t) -> bytes - raw.size) bytes raws and batch = List.map read raws in
        batch :: batches (left - List.length batch) bytes
    in
    let found = List.concat (batches most bytes) in
    let at_end = Scan.at_end scan in
    close ();
    List.iter (fun it -> Catalog.keep_pace w; enter_all catalog w c index it) found;
    let next = match List.rev found with (id, _, _) :: _ -> id ^ "\000" | [] -> from in
    if at_end && Texts.tidy w index ~all:true then None else Some next
