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
