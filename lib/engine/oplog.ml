type what = Inserted of string | Replaced of string | Changed of Query.Delta.t | Measured of string | Deleted | Command of Bson.t

type share = { ahead : int; all : int }

type entry = {
  lsn : int;
  index : int;
  share : share option;
  time : Clock.time;
  session : Bson.t option;
  ns : string;
  uuid : string;
  id : Bson.t;
  before : string option;
  what : what;
}

let nth (e : entry) = match e.share with Some { ahead; _ } -> ahead + e.index | None -> e.index

type place = { lsn : int; time : Clock.time }
type reach = { bytes : int; seconds : float; at_least : float }

let start = { lsn = 0; time = Clock.none }
let usual = { bytes = 1 lsl 30; seconds = 3. *. 86_400.; at_least = 0. }

let resized ?megabytes ?hours reach =
  let reach = match megabytes with Some m -> { reach with bytes = int_of_float (m *. 0x1p20); seconds = infinity } | None -> reach in
  match hours with
  | Some h -> let at_least = 3600. *. h in { reach with at_least; seconds = Float.max reach.seconds at_least }
  | None -> reach

(* ---- in bytes ------------------------------------------------------------------------------------- *)

let long n : Bson.t = Int64 (Int64.of_int n)
let field d name = Option.value ~default:Bson.Null (Bson.get d name)
let number d name = Option.value ~default:0 (Bson.get_int d name)
let time d = match Bson.get d "t" with Some (Timestamp { t; i }) -> Clock.make t i | _ -> Clock.none

(* The first entry of a transaction has its time, its session and its share, and those after it say how many there are before them. *)
let as_first ~time ?session ?share fields =
  let session = Option.fold ~none:[] ~some:(fun s -> [ ("s", Codec.Value s) ]) session in
  let share = Option.fold ~none:[] ~some:(fun { ahead; all } -> [ ("n", Codec.Value (Array [ Bson.int ahead; Bson.int all ])) ]) share in
  (("t", Codec.Value (Clock.timestamp time)) :: session) @ share @ fields

let share d = match Bson.get d "n" with Some (Array [ Int ahead; Int all ]) -> Some { ahead; all } | _ -> None

let as_later ~index fields = ("i", Codec.Value (Bson.int index)) :: fields

let fields ~ns ~uuid ~id ?before what =
  let v name v = (name, Codec.Value v) in
  let uuid = if uuid = "" then [] else [ v "u" (Binary { subtype = 4; data = uuid }) ] in
  let before = Option.fold ~none:[] ~some:(fun doc -> [ ("b", Codec.Raw doc) ]) before in
  let what =
    match what with
    | Inserted doc -> [ ("insert", Codec.Raw doc) ]
    | Replaced doc -> [ ("replace", Codec.Raw doc) ]
    | Changed delta -> [ v "id" id; v "update" delta ]
    | Measured rows -> [ v "id" id; ("measured", Codec.Raw rows) ]
    | Deleted -> [ v "delete" id ]
    | Command c -> [ v "command" c ]
  in
  (v "c" (String ns) :: uuid) @ before @ what

let of_bytes bytes ~lsn ~index ~share ~time ~session =
  let d = Codec.decode_fields [ "c"; "u"; "id"; "update"; "delete"; "command" ] bytes in
  let id_of doc = field (Codec.decode_fields [ "_id" ] doc) "_id" in
  let id, what =
    match (Codec.within "insert" bytes, Codec.within "replace" bytes, Codec.within "measured" bytes, Bson.get d "update", Bson.get d "command") with
    | Some doc, _, _, _, _ -> (id_of doc, Inserted doc)
    | _, Some doc, _, _, _ -> (id_of doc, Replaced doc)
    | _, _, Some rows, _, _ -> (field d "id", Measured rows)
    | _, _, _, Some delta, _ -> (field d "id", Changed delta)
    | _, _, _, _, Some command -> (Bson.Null, Command command)
    | None, None, None, None, None -> (field d "delete", Deleted)
  in
  let uuid = match field d "u" with Binary { data; _ } -> data | _ -> "" in
  { lsn; index; share; time; session; ns = Option.value ~default:"" (Bson.get_string d "c"); uuid; id; before = Codec.within "b" bytes; what }

let encode (e : entry) =
  let own = as_later ~index:e.index (fields ~ns:e.ns ~uuid:e.uuid ~id:e.id ?before:e.before e.what) in
  Codec.assemble (("lsn", Codec.Value (long e.lsn)) :: as_first ~time:e.time ?session:e.session ?share:e.share own)

let decode bytes =
  let d = Codec.decode_fields [ "lsn"; "t"; "s"; "n"; "i" ] bytes in
  of_bytes bytes ~lsn:(number d "lsn") ~index:(number d "i") ~share:(share d) ~time:(time d) ~session:(Bson.get d "s")

(* ---- where they lie ------------------------------------------------------------------------------- *)

(* From [at] on it is for the one who writes. *)
type t = {
  store : Store.t;
  meta : Store.db;
  table : Store.db;
  mutable reach : reach option;
  mutable begun : place; (* it has all that was written behind this, but for what was dropped since *)
  mutable follows : bool; (* what comes was written elsewhere a while ago, and has the time that it had there *)
  mutable at : int; (* the transaction after which what follows is right *)
  mutable front : int; (* the first entry that is there *)
  mutable last : place;
  mutable old : int; (* those before it are older than they need to be *)
  mutable spare : int; (* and those before it can go if there is no room *)
  mutable look_again : Clock.time; (* for these two *)
  mutable shrinks : bool; (* until there is some room again *)
}

let key = Store.numbered
let lsn_of raw = Store.number (Raw.key raw)
let entry t txn lsn = Store.find txn t.table (key lsn)
let begins = let decode = Raw.decode ~only:[ "i" ] in fun raw -> lsn_of raw - number (decode raw) "i"

(* A transaction at the front may have lost its beginning, and with it its time. *)
let time_in = let decode = Raw.decode ~only:[ "t" ] in fun raw -> time (decode raw)
let time_of t txn raw = Option.fold ~none:Clock.none ~some:time_in (entry t txn (begins raw))

(* Only one without entries has to say where it began. That is read, for who writes may have changed what is in memory by now. *)
let setting = "log"
let settings t txn = Option.fold ~none:Bson.Null ~some:Codec.decode (Store.get txn t.meta setting)
let begun_in given = { lsn = number given "lsn"; time = time given }
let begun t txn = begun_in (settings t txn)

let first t txn = match Store.first txn t.table with Some raw -> lsn_of raw | None -> (begun t txn).lsn + 1
let place t txn raw = { lsn = lsn_of raw; time = time_of t txn raw }
let size t txn = (Store.entries txn t.table, Store.bytes txn t.table)
let last t txn = match Store.first ~rev:true txn t.table with Some raw -> place t txn raw | None -> begun t txn

(* the first number from [low] on for which this is true, as it is for all after that one *)
let rec search low high is =
  if low >= high then high
  else let middle = (low + high) / 2 in if is middle then search low middle is else search (middle + 1) high is

(* The last one that is not later. *)
let up_to t txn moment =
  let later lsn = Option.fold ~none:false ~some:(fun raw -> time_of t txn raw > moment) (entry t txn lsn) in
  entry t txn (search (first t txn) ((last t txn).lsn + 1) later - 1)

let at t txn moment =
  match Option.map (place t txn) (up_to t txn moment) with
  | Some place -> if place.time > Clock.none then Some place else None
  | None -> let begun = begun t txn in if first t txn = begun.lsn + 1 && moment >= begun.time then Some begun else None

let transaction t txn moment = Option.bind (up_to t txn moment) (fun raw -> if time_of t txn raw = moment then Some (begins raw) else None)

(* ---- reading ---------------------------------------------------------------------------------------- *)

(* An entry can be large, and is copied only by who needs it. *)
let rec batches scan ~most () =
  if Scan.at_end scan then Seq.Nil
  else let found = Scan.next scan None ~most in Seq.append (List.to_seq found) (batches scan ~most:(min 64 (4 * most))) ()

let using t txn ~after ~upto f =
  let scan, close = Store.walk txn t.table ~at_once:64 { lo = key (after + 1); hi = (if upto = max_int then None else Some (key (upto + 1))) } in
  Fun.protect ~finally:close (fun () -> f (batches scan ~most:1))

(* what the first entry says for all of its transaction *)
type heading = { from : int; time : Clock.time; session : Bson.t option; share : share option }

let heading =
  let decode = Raw.decode ~only:[ "t"; "s"; "n" ] in
  fun raw -> let d = decode raw in { from = lsn_of raw; time = time d; session = Bson.get d "s"; share = share d }

let gather heading_ ~after ~ns ~bytes most raws =
  let decode = Raw.decode ~only:[ "i"; "c"; "command" ] in
  let rec go n bytes all h last raws =
    match if n = 0 || bytes <= 0 then Seq.Nil else raws () with
    | Seq.Nil -> (List.rev all, { lsn = last; time = h.time })
    | Cons (raw, raws) ->
      let own = decode raw and lsn = lsn_of raw in
      let h = if Bson.get own "i" = None then heading raw else h in
      let wanted = match ns with Some ns -> field own "c" = String ns || Bson.get own "command" <> None | None -> true in
      if wanted then
        let entry = of_bytes (Raw.document raw) ~lsn ~index:(lsn - h.from) ~share:h.share ~time:h.time ~session:h.session in
        go (n - 1) (bytes - raw.size) (entry :: all) h lsn raws
      else go (n - 1) bytes all h lsn raws
  in
  go most bytes [] heading_ after raws

let read t txn ~after ?(upto = max_int) ?ns ?(bytes = max_int) most =
  match entry t txn (after + 1) with
  | None -> if after + 1 < first t txn then None else Some ([], last t txn)
  | Some next -> Option.map (fun first -> using t txn ~after ~upto (gather (heading first) ~after ~ns ~bytes most)) (entry t txn (begins next))

let many = 10_000

let collections t txn ~after =
  let decode = Raw.decode ~only:[ "c"; "command" ] in
  let names raw =
    let d = decode raw in
    List.filter_map (function Some (Bson.String name) when name <> "" -> Some name | _ -> None) [ Bson.get d "c"; Bson.get (field d "command") "rename" ]
  in
  if (last t txn).lsn - after > many then None
  else Some (using t txn ~after ~upto:max_int (fun raws -> List.sort_uniq String.compare (List.concat_map names (List.of_seq raws))))

(* ---- whether it is kept ------------------------------------------------------------------------------ *)

let save t txn =
  let kept =
    match t.reach with
    | None -> []
    | Some { bytes; seconds; at_least } -> [ ("bytes", long bytes); ("seconds", Bson.Float seconds); ("atLeast", Bson.Float at_least) ]
  in
  let where = [ ("lsn", long t.begun.lsn); ("t", Clock.timestamp t.begun.time) ] and copy = if t.follows then [ ("follows", Bson.Bool true) ] else [] in
  Store.put txn t.meta setting (Codec.encode (Bson.doc (where @ kept @ copy)))

let reload t txn =
  let given = settings t txn in
  t.begun <- begun_in given;
  t.reach <-
    (match (Bson.get_int given "bytes", Bson.get_float given "seconds") with
     | Some bytes, Some seconds -> Some { bytes; seconds; at_least = Option.value ~default:0. (Bson.get_float given "atLeast") }
     | _ -> None);
  t.follows <- Bson.get given "follows" = Some (Bool true);
  t.look_again <- Clock.none;
  t.at <- -1

let reach t = t.reach
let kept t = t.reach <> None
let follows t = t.follows

(* ---- writing ------------------------------------------------------------------------------------------ *)

(* The first entry is written last, when it can have its time. What came before that has the one that was given last. *)
type added = { from : int; next : int; head : (string * Codec.part) list; given : Clock.time }

let behind { lsn; time = _ } = { from = lsn + 1; next = lsn + 1; head = []; given = Clock.none }
let nothing = behind start

let added t txn =
  if not (kept t) then nothing
  else begin
    if Store.id txn <> t.at + 1 then begin
      t.last <- last t txn;
      t.front <- first t txn;
      t.at <- Store.id txn - 1
    end;
    behind t.last
  end

let append t txn added ~ns ~uuid ~id ?before what =
  let fields = fields ~ns ~uuid ~id ?before what in
  if added.next = added.from then { added with next = added.next + 1; head = fields }
  else begin
    Store.put txn t.table (key added.next) (Codec.assemble (as_later ~index:(added.next - added.from) fields));
    { added with next = added.next + 1 }
  end

let copy t txn (e : entry) =
  let own = fields ~ns:e.ns ~uuid:e.uuid ~id:e.id ?before:e.before e.what in
  let own = if e.index = 0 then as_first ~time:e.time ?session:e.session ?share:e.share own else as_later ~index:e.index own in
  Store.put txn t.table (key e.lsn) (Codec.assemble own);
  { from = e.lsn + 1; next = e.lsn + 1; head = []; given = e.time }

(* ---- in a draft *)

let of_draft t draft =
  let table name = match Store.existing draft name with Some table -> table | None -> raise Store.Damaged in
  let own = { t with meta = table "meta"; table = table "_oplog" } in
  reload own draft;
  own

let bring t txn added ~from:(its, draft, { from; next; head; _ }) =
  let copy k = Store.put txn t.table (key (added.from + k)) (Option.get (Store.get draft its.table (key (from + k)))) in
  for k = 1 to next - from - 1 do copy k done;
  { added with next = added.from + next - from; head }

(* No number and no time is given twice. Whoever was at the end of an old log has missed what came after it, and so there is a gap in
   the numbers. *)
let keep t txn reach ~empty =
  let { reach = was; begun; _ } = t in
  let last = if was = None then begun else last t txn in
  if reach = None then begin
    Store.clear txn t.table;
    t.begun <- last
  end
  else if was = None && not (empty && last = start) then t.begun <- { lsn = last.lsn + 1; time = Clock.next ~after:last.time };
  t.reach <- reach;
  t.look_again <- Clock.none;
  t.at <- -1;
  save t txn;
  (added t txn, fun () -> t.reach <- was; t.begun <- begun)

let follow t txn follows =
  let was = t.follows in
  t.follows <- follows;
  save t txn;
  fun () -> t.follows <- was

let count added = added.next - added.from

let of_tables store meta table =
  { store; meta; table; reach = None; begun = start; follows = false; at = -1; front = 0; last = start; old = 0; spare = 0; look_again = Clock.none;
    shrinks = false }

(* where there is nothing but its format *)
let is_new txn meta = Store.entries txn meta <= 1

let make ?new_with store txn =
  let meta = Store.db txn "meta" and table = Store.db txn "_oplog" in
  if new_with <> None && is_new txn meta then ignore (keep (of_tables store meta table) txn new_with ~empty:true)

let open_ ?new_with store txn =
  match (Store.existing txn "meta", Store.existing txn "_oplog") with
  | Some meta, Some table when new_with = None || not (is_new txn meta) ->
    let t = of_tables store meta table in
    reload t txn;
    Some t
  | _ -> None

(* ---- dropping old ones -------------------------------------------------------------------------------- *)

let at_once = 64

(* Some of what is too much goes with each transaction, and then there is some room for a while. *)
let trim t txn { bytes; seconds; at_least } ~time ~added =
  if time > t.look_again then begin
    let older_than seconds = Option.fold ~none:0 ~some:begins (up_to t txn (Clock.shift time (-.seconds))) in
    t.old <- older_than seconds;
    t.spare <- (if at_least > 0. then older_than at_least else max_int);
    t.look_again <- Clock.shift time ((if at_least > 0. then Float.min at_least seconds else seconds) /. 32.)
  end;
  let size () = Store.bytes txn t.table in
  if size () > bytes then t.shrinks <- true;
  let rec go n =
    if t.shrinks && size () <= bytes / 32 * 31 then t.shrinks <- false;
    if n > 0 && t.front <= t.last.lsn && (t.front < t.old || (t.shrinks && t.front < t.spare)) then begin
      ignore (Store.del txn t.table (key t.front));
      t.front <- t.front + 1;
      go (n - 1)
    end
  in
  go (at_once + (2 * added))

(* What is written next has to be later. *)
let latest t = max t.last.time (Store.give_time t.store)

let seal t txn ?session ?share ?time ({ from; next; head; _ } as added) =
  if next = from then added
  else begin
    let time = match time with Some time -> time | None -> Clock.take (next - from) ~after:(latest t) in
    Store.put txn t.table (key from) (Codec.assemble (as_first ~time ?session ?share head));
    { from = next; next; head = []; given = time }
  end

let close t txn { next; given; _ } =
  match t.reach with
  | None -> start
  | Some _ when given = Clock.none -> t.last
  | Some reach ->
    t.at <- -1;
    trim t txn reach ~time:given ~added:(next - 1 - t.last.lsn);
    { lsn = next - 1; time = given }

let committed t ~id last = if kept t then begin t.at <- id; t.last <- last end
