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
  | Noted of Catalog.index * string  (** by one of columns *)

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

(* ---- what one index has of a document ------------------------------------------------------------------ *)

let ids w c (index : Catalog.index) : Beside.ids = if index.of_rows then Rows else Place.ids w c

(* what it reads of a document, and the _id, of which it says which one it is *)
let decode (index : Catalog.index) = Raw.decode ?only:(if index.of_rows then None else Option.map (List.cons "_id") (Key.reads index.spec))
let of_record (index : Catalog.index) doc = if index.of_rows then Measured.entries index.spec (Measured.of_bucket index.spec doc) else Index.entries index.spec doc

let of_both (index : Catalog.index) before after =
  if not index.of_rows then Index.change index.spec before after
  else let of_ = Option.fold ~none:Index.nothing ~some:(of_record index) in (of_ before, of_ after)

(* ---- what waits ------------------------------------------------------------------------------------------- *)

(* After a few documents there will be more, and then their entries wait for each other. But whether a key is in a unique index
   has to be known before the next document, and an index that is being built hears of each by itself. Texts wait elsewhere. *)
let waits ?(rows = 0) (w : work) (index : Catalog.index) =
  (w.written + rows >= 8 || not (Catalog.is_settled w index)) && index.building = None && index.spec.text = None && not (Key.guards index.spec)

let most_bytes = 16 lsl 20
let most_notes () = 4 * !Catalog.some_notes

let forget = List.iter (function Waiting (_, entries) -> Filling.back entries | Found _ | Noted _ -> ())

(* what each index gains and loses, and nothing of it if one refuses *)
let of_each (c : Catalog.collection) one =
  let add moves index = match one index with Some move -> move :: moves | None -> moves | exception e -> forget moves; raise e in
  List.fold_left add [] c.indexes

(* Another row of a bucket often has a value that is there already, and then no page is written for it. *)
let of_rows (w : work) (index : Catalog.index) ~id rows =
  let taken = if waits w index ~rows:(Measured.count rows) then Some (Catalog.gathered w index) else None in
  match taken with
  | Some entries when Measured.take entries index.spec ~id rows -> Waiting (index, entries)
  | _ ->
    let now = Measured.entries index.spec rows in
    let is_new key = Store.get w.txn (Catalog.to_read w index) (key ^ id) = None in
    let gained = if taken = None then List.filter is_new now.keys else now.keys in
    Found { index; now; lost = []; gained; again = []; beside = Beside.of_rows ~id; texts = None }

let of_new (w : work) (c : Catalog.collection) ~check ~id doc ~encoded =
  let one (index : Catalog.index) =
    let ids = ids w c index in
    match index.blocks with
    | Some blocks -> Some (Noted (index, Blocks.note (Lazy.force blocks) encoded))
    | None when index.of_rows -> Some (of_rows w index ~id (Measured.of_bucket index.spec (Lazy.force doc)))
    | None when waits w index && Filling.take_new (Catalog.gathered w index) index.spec ids ~id encoded -> Some (Waiting (index, Catalog.gathered w index))
    | None ->
      let doc = Lazy.force doc in
      let now = Index.entries index.spec doc and texts = Texts.of_change index ~id ~after:doc () in
      if check && Key.guards index.spec then check_alone w c index ~id doc now.keys;
      Some (Found { index; now; lost = []; gained = now.keys; again = []; beside = Index.beside index.spec ids ~id now doc; texts })
  in
  of_each c one

(* What is to be noted of one that lies there still as it was before: nothing, if that would say the same. *)
let note_of_change (w : work) c blocks ~id = function
  | None -> Some Blocks.gone
  | Some encoded ->
    let note = Blocks.note blocks (Lazy.force encoded) and before = Option.bind (Catalog.table w c) (fun records -> Store.find w.txn records id) in
    if Option.fold ~none:false ~some:(fun raw -> String.equal (Blocks.note_of blocks raw) note) before then None else Some note

let of_change (w : work) (c : Catalog.collection) ~check ~id ?before ?after ?rows () =
  let encoded = Option.map snd after and after = Option.map fst after in
  let touches = match (before, after) with Some a, Some b -> Key.touches a b | _ -> Fun.const true in
  let one ({ spec; _ } as index : Catalog.index) =
    match (rows, index.blocks) with
    | Some rows, _ when index.of_rows -> Some (of_rows w index ~id (Lazy.force rows))
    | _ when not (touches spec) -> None
    | _, Some blocks -> Option.map (fun note -> Noted (index, note)) (note_of_change w c (Lazy.force blocks) ~id encoded)
    | _, None ->
      let old, now = of_both index before after and ids = ids w c index in
      let gained = Key.minus now.keys old.keys and beside e = Option.fold ~none:"" ~some:(Index.beside spec ids ~id e) in
      if check && Key.guards spec then Option.iter (fun doc -> check_alone w c index ~id doc gained) after;
      let own = beside now after in
      let again =
        match (before, after) with
        | Some _, Some doc when (spec.kind = Wildcard || List.compare_lengths gained now.keys <> 0) && not (String.equal (beside old before) own) ->
          Key.minus (of_record index doc).keys gained
        | _ -> []
      in
      Some (Found { index; now; lost = Key.minus old.keys now.keys; gained; again; beside = own; texts = Texts.of_change index ~id ?before ?after () })
  in
  of_each c one

let guarded moves =
  let one = function
    | Found { index; gained; _ } when Key.guards index.spec -> List.map (fun key -> (index, key)) gained
    | Found _ | Waiting _ | Noted _ -> []
  in
  List.concat_map one moves

let write_one catalog (w : work) c ~id = function
  | Waiting (index, entries) ->
    let arrays = Filling.arrays entries (List.length index.spec.fields) in
    if arrays <> [] then Catalog.note w catalog c index ~arrays ~cut:false
  | Noted (index, note) -> Catalog.note_document w c index ~id note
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

let entered = function Waiting (_, entries) -> Filling.taken entries | Found { gained; _ } -> List.length gained | Noted _ -> 0
let left = function Waiting _ | Noted _ -> 0 | Found { lost; _ } -> List.length lost
let sum of_ moves = List.fold_left (fun n move -> n + of_ move) 0 moves

let write catalog (w : work) c ~id moves =
  List.iter (write_one catalog w c ~id) moves;
  Option.iter (fun effort -> Effort.write effort ~entered:(sum entered moves) ~left:(sum left moves)) w.effort;
  w.written <- w.written + 1;
  if List.exists (fun (_, entries) -> Filling.bytes entries > most_bytes) w.gathered then Catalog.settle w;
  if w.notes >= most_notes () then Catalog.pack_columns w

(* ---- of documents that are there ---------------------------------------------------------------------------- *)

let enter_all catalog (w : work) c (index : Catalog.index) (id, doc, (e : Index.entries)) =
  if Key.is_unique index.spec then check_alone w c index ~id doc e.keys;
  note catalog w c index e;
  List.iter (enter w index ~id ~beside:(Index.beside index.spec (ids w c index) ~id e doc)) e.keys;
  Texts.enter w index ~id doc

(* What one index has of a document. If that is refused all of the document is told, not only what the index reads. *)
let of_raw (index : Catalog.index) =
  let decode = decode index in
  fun raw ->
    let doc = decode raw in
    let entries = try of_record index doc with Refused.Refused _ -> of_record index (Raw.decode raw) in
    (Raw.key raw, doc, entries)

let enter_again catalog (w : work) c index id =
  let raw = Option.bind (Catalog.table w c) (fun records -> Store.find w.txn records id) in
  Option.iter (fun raw -> enter_all catalog w c index (of_raw index raw)) raw

(* Reads what an index is to have of a document, and gives what writes it there. *)
let entering catalog (w : work) c (index : Catalog.index) =
  match index.blocks with
  | None -> let read = of_raw index in fun raw -> let it = read raw in fun () -> enter_all catalog w c index it
  | Some blocks ->
    let note = Blocks.note_of (Lazy.force blocks) in
    fun raw -> let id = Raw.key raw and note = note raw in fun () -> Catalog.note_document w c index ~id note

(* What is left to be done, some of it at a time: of texts once it has all of them. Whether that was all. *)
let tidy (w : work) (index : Catalog.index) ~documents ~at_end =
  match index.blocks with
  | None -> at_end && Texts.tidy w index ~all:true
  | Some blocks -> (not (Catalog.pack_some w index (Lazy.force blocks) ~documents)) && at_end

let has_twice (w : work) c (index : Catalog.index) ~key ~id =
  let doc = Raw.decode (Option.get (Store.find w.txn (Option.get (Catalog.table w c)) id)) in
  duplicate w index.spec (Key.values index.spec doc ~of_key:(fun k -> String.equal (Index.shorten k) key))

(* All the words of a document take much longer than what other indexes have of it. *)
let most_text = 1024 * 1024

let fill catalog (w : work) c (index : Catalog.index) ~from ~most =
  match Catalog.table w c with
  | None -> None
  | Some records ->
    let scan, close = Store.walk w.txn records { lo = from; hi = None } and enter = entering catalog w c index in
    let at_once, bytes = if Option.is_some index.spec.text then (50, most_text) else (most, max_int) in
    (* where the documents lie, so nothing is written before all are read *)
    let rec batches left bytes =
      if left <= 0 || bytes <= 0 || Scan.at_end scan then []
      else
        let raws = Scan.next scan None ~most:(Int.min left at_once) in
        let bytes = List.fold_left (fun bytes (raw : Raw.t) -> bytes - raw.size) bytes raws and batch = List.map (fun raw -> (Raw.key raw, enter raw)) raws in
        batch :: batches (left - List.length batch) bytes
    in
    let found = List.concat (batches most bytes) in
    let at_end = Scan.at_end scan in
    close ();
    List.iter (fun (_, enter) -> Catalog.keep_pace w; enter ()) found;
    let next = match List.rev found with (id, _) :: _ -> id ^ "\000" | [] -> from in
    if tidy w index ~documents:records ~at_end then None else Some next
