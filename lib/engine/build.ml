open Query

type way = { read : 'a. ([ `R | `W ] Catalog.work -> 'a) -> 'a; write : 'a. (Write.work -> 'a) -> 'a; pause : unit -> unit }

let within (w : Write.work) = { read = (fun f -> f (w :> [ `R | `W ] Catalog.work)); write = (fun f -> f w); pause = (fun () -> Catalog.keep_pace w) }

(* Documents in one transaction: pages that others give up are free only once nobody reads as of before. *)
let at_a_time = 4000

type gathered = { entries : Filling.t; mutable arrays : int list; paths : (string, int) Hashtbl.t; mutable cut : bool }

let add g (index : Catalog.index) ids read raw =
  let id, doc, (e : Index.entries) = read raw in
  g.arrays <- Index.join e.arrays g.arrays;
  g.cut <- g.cut || e.cut;
  List.iter (fun (path, what) -> Hashtbl.replace g.paths path (what lor Option.value ~default:0 (Hashtbl.find_opt g.paths path))) e.paths;
  let beside = Index.beside index.spec ids ~id e doc in
  List.iter (fun key -> Filling.add g.entries ~key ~id ~beside) e.keys

(* those that C cannot do *)
let take g (index : Catalog.index) ids decode scan =
  if not index.of_rows then Filling.take g.entries scan index.spec ids
  else
    let is_left raw = not (Measured.take g.entries index.spec ~id:(Raw.key raw) (Measured.of_bucket index.spec (decode raw))) in
    List.filter is_left (Scan.next scan None ~most:64)

(* the entries of the next documents, and where to go on *)
let gather (w : _ Catalog.work) c (index : Catalog.index) g ~from ~share =
  Option.bind (Catalog.table w c) @@ fun records ->
  let scan, close = Store.walk w.txn records ~certain:(index.spec.partial = None) { lo = from; hi = None } and decode = Entries.decode index in
  let ids = Entries.ids w c index and read = Entries.of_raw index in
  while not (Scan.at_end scan || Scan.documents scan >= at_a_time || Filling.bytes g.entries > share) do
    List.iter (add g index ids read) (take g index ids decode scan);
    Catalog.keep_pace w
  done;
  let next = if Scan.at_end scan then None else Some (Filling.last g.entries ^ "\000") in
  close ();
  next

let put t (w : Write.work) c (index : Catalog.index) g =
  Catalog.note w t.Write.catalog c index ~arrays:(Index.join g.arrays (Filling.arrays g.entries (List.length index.spec.fields))) ~cut:g.cut;
  Hashtbl.iter (fun path what -> Catalog.note_path w index (path, what)) g.paths;
  match Store.fill w.txn (Catalog.to_write index) g.entries ~unique:(Key.is_unique index.spec) with
  | Done -> false
  | More -> true
  | Twice -> let key, id = Filling.now g.entries in Entries.has_twice w c index ~key ~id

let rec in_parts most = function
  | [] -> []
  | l -> List.of_seq (Seq.take most (List.to_seq l)) :: in_parts most (List.of_seq (Seq.drop most (List.to_seq l)))

(* Those that others have written since it was begun. Whoever writes notes them, so they are looked at only while nobody else can. *)
let written (index : Catalog.index) = Option.fold ~none:[] ~some:Filling.left_out index.building

(* From here on nobody notes any. *)
let written_by_now { write; _ } (index : Catalog.index) = write (fun _ -> let ids = written index in index.building <- None; ids)

(* they have their entries already, unless what was written has been undone *)
let enter_again (t : Write.t) { write; pause; _ } c index ids =
  List.iter (fun ids -> write (fun w -> List.iter (Entries.enter_again t.catalog w c index) ids); pause ()) (in_parts 1000 ids)

let fill_sorted ~share (t : Write.t) ({ read; write; pause } as way) c (index : Catalog.index) =
  let entries = match index.building with Some filling -> filling | None -> Filling.create () in
  let g = { entries; arrays = []; paths = Hashtbl.create 8; cut = false } in
  let rec gather_all from =
    let next = read (fun w -> gather w (Catalog.seen w.catalog c) index g ~from ~share) in
    pause ();
    if next <> None && Filling.bytes entries > share then Store.put_aside t.store entries;
    Option.iter gather_all next
  in
  Fun.protect ~finally:(fun () -> Filling.clear entries) (fun () ->
      gather_all "";
      Store.arrange t.store entries;
      while write (fun w -> put t w c index g) do pause () done);
  enter_again t way c index (written_by_now way index)

(* ---- of texts, whose words an index sorts itself ----------------------------------------------------------------------- *)

(* What is read in one transaction. *)
let read_at_once = 1 lsl 20

(* those of the next documents, how much work they are, and where to go on *)
let next_texts (w : _ Catalog.work) c (spec : Key.spec) text ~from =
  let read records =
    let scan, close = Store.walk w.txn records { lo = from; hi = None } and decode = Raw.decode ?only:(Key.reads spec) in
    let look (found, size, _) (raw : Raw.t) =
      let id = Raw.key raw in
      let of_doc = Key.text_document spec text ~id in
      let text = try of_doc (decode raw) with Refused.Refused _ -> of_doc (Raw.decode raw) in
      let of_text = Option.fold ~none:0 ~some:(fun (document : Text_index.document) -> document.size) text in
      (Option.fold ~none:found ~some:(fun text -> text :: found) text, size + of_text + 100 + (raw.size / 8), id)
    in
    let rec go ((found, size, last) as sofar) =
      if Scan.at_end scan then (List.rev found, size, None)
      else if size > read_at_once then (List.rev found, size, Some (last ^ "\000"))
      else go (List.fold_left look sofar (Scan.next scan None ~most:50))
    in
    let all = go ([], 0, from) in
    close ();
    all
  in
  Option.fold ~none:([], 0, None) ~some:read (Catalog.table w c)

let fill_texts ~share t way c (index : Catalog.index) text =
  let rec read ~left from =
    let documents, size, next = way.read (fun w -> next_texts w (Catalog.seen w.catalog c) index.spec text ~from) in
    way.pause ();
    match next with
    | Some from when size < left -> let others, next = read ~left:(left - size) from in (documents @ others, next)
    | _ -> (documents, next)
  in
  let gather documents = Elsewhere.able (fun () -> Texts.gather text documents ~pause:(fun () -> if not (Elsewhere.go ()) then way.pause ())) in
  let rec tidy ~all = if not (way.write (fun w -> Texts.tidy w index ~all)) then begin way.pause (); tidy ~all end in
  (* whoever has begun it before, and may have ended in the middle of it, has put some of them there *)
  let is_begun = way.write (fun w -> Store.entries w.txn (Catalog.to_write index) > 0) in
  let rec go from =
    let documents, next = read ~left:share from in
    let put = gather documents in
    way.write (fun w ->
        let there = Hashtbl.create 16 in
        List.iter (fun id -> Hashtbl.replace there id ()) (written index);
        put w index ~without:(fun id -> Hashtbl.mem there id || (is_begun && Texts.is_there w index text id)));
    way.pause ();
    tidy ~all:false;
    Option.iter go next
  in
  go "";
  enter_again t way c index (written_by_now way index);
  tidy ~all:true

(* ---- of columns ----------------------------------------------------------------------------------------------------- *)

(* Each is looked at while it is written, so others can be at the same index. *)
let rec fill_one_by_one (t : Write.t) way c (index : Catalog.index) ~from =
  match way.write (fun w -> Entries.fill t.catalog w c index ~from ~most:at_a_time) with
  | Some next -> way.pause (); fill_one_by_one t way c index ~from:next
  | None -> index.building <- None

(* What others write meanwhile they note in it, and that counts more than what was read before. Whole blocks are only written if it has none yet: another
   process can have begun it, and be at it still. *)
let fill_columns t way c (index : Catalog.index) =
  let blocks = Blocks.make index.spec.columns and table = Catalog.to_write index in
  let read from w =
    let gather documents = Store.gather w.Catalog.txn blocks ~documents from in
    Option.fold ~none:true ~some:gather (Catalog.table w (Catalog.seen w.catalog c))
  in
  let pack w = Option.fold ~none:false ~some:(fun documents -> Catalog.pack_some w index blocks ~documents) (Catalog.table w c) in
  let rec go from =
    let over = way.read (read from) in
    let is_put = way.write (fun w -> Store.put_blocks w.txn table blocks) in
    way.pause ();
    if not is_put then fill_one_by_one t way c index ~from
    else if not over then go (Blocks.last blocks ^ "\000")
    else begin
      while way.write pack do way.pause () done;
      index.building <- None
    end
  in
  go ""

let fill ?(share = 64 lsl 20) t way c (index : Catalog.index) =
  match index.spec with
  | { kind = Columns; _ } -> fill_columns t way c index
  | { text = None; _ } -> fill_sorted ~share t way c index
  (* no two documents may have the same word *)
  | { text = Some _; _ } when Key.guards index.spec -> fill_one_by_one t way c index ~from:""
  | { text = Some text; _ } -> fill_texts ~share:(share / 8) t way c index text
