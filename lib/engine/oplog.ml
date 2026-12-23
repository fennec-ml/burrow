type op = Insert | Update | Delete | Command
type entry = { lsn : int64; ts : float; op : op; ns : string; id : Bson.t; doc : Bson.t option }
type t = { table : Store.db; keep : int; mutable next : int64 }

let letter = function Insert -> "i" | Update -> "u" | Delete -> "d" | Command -> "c"

let head ~lsn ~ts op ~ns ~id : (string * Bson.t) list =
  [ ("lsn", Int64 lsn); ("ts", Date (Int64.of_float (ts *. 1000.))); ("op", String (letter op)); ("ns", String ns); ("id", id) ]

let bson_of_entry e =
  Bson.Document (head ~lsn:e.lsn ~ts:e.ts e.op ~ns:e.ns ~id:e.id @ match e.doc with Some d -> [ ("o", d) ] | None -> [])

let entry_of_bson d =
  { lsn = (match Bson.get d "lsn" with Some (Int64 n) -> n | Some (Int n) -> Int64.of_int n | _ -> 0L);
    ts = (match Bson.get d "ts" with Some (Date ms) -> Int64.to_float ms /. 1000. | _ -> 0.);
    op = (match Bson.get_string d "op" with Some "i" -> Insert | Some "u" -> Update | Some "c" -> Command | _ -> Delete);
    ns = Option.value ~default:"" (Bson.get_string d "ns");
    id = Option.value ~default:Bson.Null (Bson.get d "id");
    doc = Bson.get d "o" }

let key lsn = let b = Bytes.create 8 in Bytes.set_int64_be b 0 lsn; Bytes.unsafe_to_string b
let lsn_of key = String.get_int64_be key 0

let end_ t txn ~rev = match Store.entries_of txn t.table ~rev Store.everything () with Cons ((key, _), _) -> lsn_of key | Nil -> 0L
let last t txn = end_ t txn ~rev:true
let first t txn = end_ t txn ~rev:false
let resume t txn = t.next <- Int64.succ (last t txn)

let open_ ~keep store =
  let txn = Store.begin_write store in
  let table = Store.db txn "_oplog" in
  let t = { table; keep; next = 1L } in
  resume t txn;
  ignore (Store.commit txn);
  t

let append t txn op ~ns ~id doc =
  if t.keep > 0 then begin
    let lsn = t.next in
    t.next <- Int64.succ lsn;
    let head = List.map (fun (name, v) -> (name, Codec.Value v)) (head ~lsn ~ts:(Unix.gettimeofday ()) op ~ns ~id) in
    Store.put txn t.table (key lsn) (Codec.assemble (match doc with Some d -> head @ [ ("o", Raw d) ] | None -> head))
  end

let record t txn e =
  t.next <- Int64.succ e.lsn;
  Store.put txn t.table (key e.lsn) (Codec.encode (bson_of_entry e))

let trim t txn =
  let from = Int64.sub t.next (Int64.of_int (max 1 t.keep)) in
  if Int64.compare from 1L > 0 then
    let old = List.of_seq (Store.entries_of txn t.table { lo = ""; hi = Some (key from) }) in
    List.iter (fun (key, _) -> ignore (Store.del txn t.table key)) old

let after t txn lsn ~limit =
  Store.entries_of txn t.table { lo = key (Int64.succ lsn); hi = None }
  |> Seq.take limit
  |> Seq.map (fun (_, data) -> entry_of_bson (Codec.decode data))
  |> List.of_seq
