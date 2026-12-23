let limits w c = match Catalog.kind w c with Capped limits -> Some limits | Ordinary | View _ | Clustered _ | Series _ -> None

let count t w c change = if limits w c <> None then Catalog.set_tally t w c (change (Catalog.tally t w c))
let entered t w c size = count t w c (fun { next; bytes } -> { next = next + 1; bytes = bytes + size })
let grown t w c size = count t w c (fun tally -> { tally with bytes = tally.bytes + size })

let too_much t (w : _ Catalog.work) c =
  match (limits w c, Catalog.table w c) with
  | Some { size; most }, Some records ->
    let n = Store.entries w.txn records in
    let over = (Catalog.tally t w c).bytes > size || match most with Some most -> n > most | None -> false in
    if over && n > 1 then Store.first w.txn records else None
  | _ -> None

(* ---- of an ordinary collection ----------------------------------------------------------------------- *)

(* the key of the first of the newest documents that fit *)
let first_that_fits (w : _ Catalog.work) records size =
  let rec go used key entries =
    match entries () with
    | Seq.Cons ((next, data), rest) when key = "" || used + String.length data <= size -> go (used + String.length data) next rest
    | _ -> key
  in
  go 0 "" (Store.entries_of w.txn records ~rev:true Store.everything)

let take t (w : _ Catalog.work) (c : Catalog.collection) ~from =
  match (limits w c, Catalog.table w from) with
  | Some { size; _ }, Some theirs ->
    let records = Catalog.create t w c in
    let put (tally : Catalog.tally) (_, data) : Catalog.tally =
      Catalog.keep_pace w;
      Store.put w.txn records (Store.numbered tally.next) data;
      { next = tally.next + 1; bytes = tally.bytes + String.length data }
    in
    Catalog.set_tally t w c (Seq.fold_left put { next = 1; bytes = 0 } (Store.entries_of w.txn theirs { lo = first_that_fits w theirs size; hi = None }))
  | _ -> ()
