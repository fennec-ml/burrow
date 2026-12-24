open Query

type t = { index : Catalog.index; calculation : Calculation.t; plan : Way.plan; takes : int }

let plan_of index : Way.plan = Plan.(of_scan (scan (Entries index) [ run [ everything ] ]))
let numbers (index : Catalog.index) (c : Calculation.t) = Blocks.numbers index.spec.columns c.fields

(* To begin takes as long as to look at thirty documents. *)
let begun = 150

(* A field that decides which rows count takes ten instructions for each row, and one that is only read twice as many, where a document takes thousands. What is
   noted takes as much as one that an entry leads to, and where only the document knows a value, one goes there. *)
let to_read (w : _ Catalog.work) records index (c : Calculation.t) ~found =
  let table = Catalog.to_read w index and rows = Store.entries w.txn records and fields = Array.length c.fields in
  let asking = Store.asking w.txn table ~fields:(Array.length index.spec.columns) in
  let asked field number =
    let all = if number < 0 then rows else asking.(number) in
    if field < c.deciding then all else all * Int.min found rows / Int.max 1 rows
  in
  let looked_up = Array.fold_left ( + ) 0 (Array.mapi asked (numbers index c)) in
  begun + (rows * ((2 * fields) - c.deciding) / 16) + ((Store.notes w.txn table + looked_up) * Way.costs.fetched)

let choose (w : _ Catalog.work) (c : Catalog.collection) records selector ~(usual : Way.weight) ~calculation =
  let hint = match w.hint with Some { on; index; _ } when String.equal on c.name -> Some index | _ -> None in
  let is_named (i : Catalog.index) = Option.fold ~none:true ~some:(String.equal i.spec.name) hint in
  match List.filter (fun (i : Catalog.index) -> i.spec.kind = Columns && (not i.spec.hidden) && is_named i && Catalog.usable w i) c.indexes with
  | [] -> None
  | first :: others -> (
    let most = if hint = None then Lazy.force usual.takes else max_int in
    (* it takes at least so much, for a single field *)
    if most <= begun + (Store.entries w.txn records / 16) then None
    else
      match calculation ?test:(if Matcher.is_all selector then None else Some (Raw.test selector)) () with
      | Some calculation when hint <> None || Calculation.reads_only_fields calculation ->
        let found = Lazy.force usual.found in
        let made index = { index; calculation; plan = plan_of index; takes = to_read w records index calculation ~found } in
        let less a index = let b = made index in if b.takes < a.takes then b else a in
        let best = List.fold_left less (made first) others in
        if best.takes < most then Some best else None
      | _ -> None)

let read (w : _ Catalog.work) records t (way : Way.t) calculation =
  let documents = Store.columns w.txn ~index:(Catalog.to_read w t.index) ~documents:records calculation (numbers t.index t.calculation) in
  Way.passed way (Store.entries w.txn records) ~documents;
  Way.matched way (Calculate.arrived calculation)
