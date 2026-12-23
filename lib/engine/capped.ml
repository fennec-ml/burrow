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

let at_a_time = 1000

(* the key of the first of the newest documents that fit *)
let first_that_fits (w : _ Catalog.work) records size =
  let rec go used key entries =
    match entries () with
    | Seq.Cons ((next, data), rest) when key = "" || used + String.length data <= size -> go (used + String.length data) next rest
    | _ -> key
  in
  go 0 "" (Store.entries_of w.txn records ~rev:true Store.everything)

(* A number sorts before every encoded id, so the new places are behind who goes through the old ones. *)
let take_over t (w : _ Catalog.work) (c : Catalog.collection) ~size =
  let records = Catalog.create t w c in
  let first = first_that_fits w records size and tally = ref { Catalog.next = 1; bytes = 0 } in
  let move (key, data) =
    ignore (Store.del w.txn records key);
    if key >= first then begin
      Store.put w.txn records (Place.numbered !tally.next) data;
      tally := { next = !tally.next + 1; bytes = !tally.bytes + String.length data }
    end
    else if Fanout.count (Live.fan c.live) > 0 then
      let doc = Codec.decode data in
      Catalog.changed w c ~id:(Option.value ~default:Bson.Null (Bson.get doc "_id")) ~before:doc ()
  in
  let rec go from =
    match List.of_seq (Store.entries_of w.txn records ~most:at_a_time { lo = from; hi = None }) with
    | [] -> ()
    | some -> Catalog.keep_pace w; List.iter move some; go (fst (List.nth some (List.length some - 1)) ^ "\000")
  in
  go "\001";
  Catalog.set_tally t w c !tally
