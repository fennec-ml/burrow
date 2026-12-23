open Query

type way = { read : 'a. ([ `R | `W ] Catalog.work -> 'a) -> 'a; write : 'a. (Write.work -> 'a) -> 'a; pause : unit -> unit }

let within (w : Write.work) = { read = (fun f -> f (w :> [ `R | `W ] Catalog.work)); write = (fun f -> f w); pause = (fun () -> Catalog.keep_pace w) }

(* Documents in one transaction: pages that others give up are free only once nobody reads as of before. *)
let at_a_time = 4000

type gathered = { entries : Filling.t; mutable arrays : int list; mutable cut : bool }

let join a b = match (a, b) with [], c | c, [] -> c | _ -> List.map2 ( lor ) a b

let add g (spec : Key.spec) decode raw =
  let e = Index.entries spec (decode raw) in
  g.arrays <- join e.arrays g.arrays;
  g.cut <- g.cut || e.cut;
  List.iter (fun key -> Filling.add g.entries ~key ~id:(Raw.key raw)) e.keys

(* the entries of the next documents, and where to go on *)
let gather (w : _ Catalog.work) c (spec : Key.spec) g ~from ~share =
  Option.bind (Catalog.table w c) @@ fun records ->
  let scan, close = Store.walk w.txn records ~certain:(spec.partial = None) { lo = from; hi = None } and decode = Raw.decode ?only:(Key.reads spec) in
  while not (Scan.at_end scan || Scan.documents scan >= at_a_time || Filling.bytes g.entries > share) do
    List.iter (add g spec decode) (Filling.take g.entries scan spec)
  done;
  let next = if Scan.at_end scan then None else Some (Filling.last g.entries ^ "\000") in
  close ();
  next

let put t (w : Write.work) c (index : Catalog.index) g =
  Catalog.note w t.Write.catalog c index ~arrays:(join g.arrays (Filling.arrays g.entries (List.length index.spec.fields))) ~cut:g.cut;
  match Store.fill w.txn (Catalog.to_write index) g.entries ~unique:(Key.is_unique index.spec) with
  | Done -> false
  | More -> true
  | Twice -> let key, id = Filling.now g.entries in Entries.has_twice w c index ~key ~id

let rec in_parts most = function
  | [] -> []
  | l -> List.of_seq (Seq.take most (List.to_seq l)) :: in_parts most (List.of_seq (Seq.drop most (List.to_seq l)))

(* An index of texts sorts their words itself. *)
let rec fill_texts (t : Write.t) way c (index : Catalog.index) ~from =
  match way.write (fun w -> Entries.fill t.catalog w c index ~from ~most:at_a_time) with
  | Some next -> way.pause (); fill_texts t way c index ~from:next
  | None -> index.building <- None

let fill_sorted ~share (t : Write.t) { read; write; pause } c (index : Catalog.index) =
  let entries = match index.building with Some filling -> filling | None -> Filling.create () in
  let g = { entries; arrays = []; cut = false } in
  let rec gather_all from =
    let before = Filling.count entries in
    (* a reading is done again if the catalog has changed meanwhile *)
    let next = read (fun w -> Filling.keep entries before; gather w c index.spec g ~from ~share) in
    pause ();
    if next <> None && Filling.bytes entries > share then Store.put_aside t.store entries;
    Option.iter gather_all next
  in
  Fun.protect ~finally:(fun () -> Filling.clear entries) (fun () ->
      gather_all "";
      Store.arrange t.store entries;
      while write (fun w -> put t w c index g) do pause () done);
  index.building <- None;
  (* they have their entries already, unless what was written has been undone *)
  List.iter (fun ids -> write (fun w -> List.iter (Entries.enter_again t.Write.catalog w c index) ids); pause ()) (in_parts 1000 (Filling.left_out entries))

let fill ?(share = 64 lsl 20) t way c (index : Catalog.index) =
  if Option.is_some index.spec.text then fill_texts t way c index ~from:"" else fill_sorted ~share t way c index
