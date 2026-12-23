type op = Insert | Update | Delete | Command
type what = Nothing | Document of string | Changed of Query.Delta.t
type entry = { lsn : int64; time : Clock.time; wall : float; op : op; ns : string; id : Bson.t; what : what }
type place = { lsn : int64; time : Clock.time }
type t = { table : Store.db; keep : int; mutable next : int64; mutable last : Clock.time }

let letter = function Insert -> "i" | Update -> "u" | Delete -> "d" | Command -> "c"
let number = function Some (Bson.Int64 n) -> n | Some (Int n) -> Int64.of_int n | _ -> 0L
let time = function Some (Bson.Timestamp { t; i }) -> (t, i) | _ -> (0, 0)
let milliseconds seconds = Bson.Date (Int64.of_float (Float.round (seconds *. 1000.)))

let assemble ~lsn ~time:(t, i) ~wall op ~ns ~id what =
  let v name v = (name, Codec.Value v) in
  Codec.assemble
    ([ v "lsn" (Int64 lsn); v "ts" (Timestamp { t; i }); v "wall" (milliseconds wall); v "op" (String (letter op)); v "ns" (String ns); v "id" id ]
    @ match what with Nothing -> [] | Document doc -> [ ("o", Raw doc) ] | Changed delta -> [ v "d" delta ])

let encode (e : entry) = assemble ~lsn:e.lsn ~time:e.time ~wall:e.wall e.op ~ns:e.ns ~id:e.id e.what

let decode s : entry =
  let d = Codec.decode_fields [ "lsn"; "ts"; "wall"; "op"; "ns"; "id"; "d" ] s in
  { lsn = number (Bson.get d "lsn");
    time = time (Bson.get d "ts");
    wall = (match Bson.get d "wall" with Some (Date ms) -> Int64.to_float ms /. 1000. | _ -> 0.);
    op = (match Bson.get_string d "op" with Some "i" -> Insert | Some "u" -> Update | Some "c" -> Command | _ -> Delete);
    ns = Option.value ~default:"" (Bson.get_string d "ns");
    id = Option.value ~default:Bson.Null (Bson.get d "id");
    what = (match Bson.get d "d" with Some delta -> Changed delta | None -> ( match Codec.within "o" s with Some doc -> Document doc | None -> Nothing)) }

(* ---- where they lie ------------------------------------------------------------------------------- *)

let key lsn = let b = Bytes.create 8 in Bytes.set_int64_be b 0 lsn; Bytes.unsafe_to_string b
let lsn_of raw = String.get_int64_be (Raw.key raw) 0
let field name raw = Bson.get (Raw.decode ~only:[ name ] raw) name

let place raw = { lsn = lsn_of raw; time = time (field "ts" raw) }
let start = { lsn = 0L; time = (0, 0) }

(* An entry can be large, and is copied only by who needs it. *)
let rec batches scan ~most () =
  if Scan.at_end scan then Seq.Nil
  else let found = Scan.next scan None ~most in Seq.append (List.to_seq found) (batches scan ~most:(min 64 (4 * most))) ()

let using t txn ?(rev = false) range f =
  let scan, close = Store.scan txn ~records:t.table ~at_once:64 [ { table = t.table; entries = false; backwards = rev; runs = [ { prefix = 0; ranges = [ range ] } ] } ] in
  Fun.protect ~finally:close (fun () -> f (batches scan ~most:1))

let edge t txn ~rev = using t txn ~rev Store.everything (fun raws -> match raws () with Cons (raw, _) -> Some raw | Nil -> None)
let behind t txn lsn = using t txn { lo = key lsn; hi = None } (fun raws -> match raws () with Cons (raw, _) -> Some (place raw) | Nil -> None)
let last t txn = match edge t txn ~rev:true with Some raw -> place raw | None -> start
let first t txn = match edge t txn ~rev:false with Some raw -> lsn_of raw | None -> 0L

let resume t txn =
  match edge t txn ~rev:true with
  | None -> t.next <- 1L; t.last <- (0, 0)
  | Some raw -> t.next <- Int64.succ (lsn_of raw); t.last <- (place raw).time

let at t txn time =
  let not_later (place : place) = compare place.time time <= 0 in
  (* between one that is not later, and a number behind all of those *)
  let rec go (low : place) high =
    if Int64.compare (Int64.sub high low.lsn) 1L <= 0 then low
    else
      let middle = Int64.add low.lsn (Int64.div (Int64.sub high low.lsn) 2L) in
      match behind t txn middle with Some there when Int64.compare there.lsn high < 0 && not_later there -> go there high | _ -> go low middle
  in
  match edge t txn ~rev:false with
  | None -> Some start
  | Some raw when not_later (place raw) -> Some (go (place raw) (Int64.succ (last t txn).lsn))
  | Some raw -> if lsn_of raw = 1L then Some start else None

(* ---- writing ------------------------------------------------------------------------------------------ *)

let open_ ~keep store =
  let txn = Store.begin_write store in
  let table = Store.db txn "_oplog" in
  let t = { table; keep; next = 1L; last = (0, 0) } in
  resume t txn;
  ignore (Store.commit txn);
  t

let kept t = t.keep > 0

let append t txn op ~ns ~id what =
  if kept t then begin
    let lsn = t.next in
    t.next <- Int64.succ lsn;
    t.last <- Clock.next ~after:t.last;
    Store.put txn t.table (key lsn) (assemble ~lsn ~time:t.last ~wall:(Unix.gettimeofday ()) op ~ns ~id what)
  end

let record t txn (e : entry) =
  t.next <- Int64.succ e.lsn;
  Store.put txn t.table (key e.lsn) (encode e)

let trim t txn =
  let from = Int64.sub t.next (Int64.of_int (max 1 t.keep)) in
  if Int64.compare from 1L > 0 then
    let old = using t txn { lo = ""; hi = Some (key from) } (fun raws -> List.of_seq (Seq.map Raw.key raws)) in
    List.iter (fun key -> ignore (Store.del txn t.table key)) old

(* ---- reading --------------------------------------------------------------------------------------------- *)

let goes_on t txn ~after:(after : place) = Int64.compare (first t txn) (Int64.succ after.lsn) <= 0

let read t txn ~after ?ns ?(bytes = max_int) most =
  let is_about name raw = field "ns" raw = Some (String name) || field "op" raw = Some (String (letter Command)) in
  let wanted raw = match ns with Some ns -> is_about ns raw | None -> true in
  let rec go n bytes all last raws =
    match if n = 0 || bytes <= 0 then Seq.Nil else raws () with
    | Seq.Nil -> (List.rev all, Option.fold ~none:after ~some:place last)
    | Cons (raw, raws) when wanted raw -> go (n - 1) (bytes - raw.Raw.size) (decode (Raw.document raw) :: all) (Some raw) raws
    | Cons (raw, raws) -> go (n - 1) bytes all (Some raw) raws
  in
  using t txn { lo = key (Int64.succ after.lsn); hi = None } (go most bytes [] None)
