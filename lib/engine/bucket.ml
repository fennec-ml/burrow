open Query

type measurement = { time : int64; fields : (string * Bson.t) list; encoded : string }
type range = { mutable least : Bson.t; mutable greatest : Bson.t; mutable row : int }
type t = { id : Bson.t; meta : Bson.t option; count : int; ranges : (string * range) list; columns : string }

let most = 1000
let most_bytes = 32 * 1024

(* ---- its id --------------------------------------------------------------------------------------- *)

(* The time as bytes that sort as it does, and something of its own. *)
let id_with time own : Bson.t =
  let data = Bytes.create 16 in
  Bytes.set_int64_be data 0 (Int64.logxor time Int64.min_int);
  Bytes.set_int64_be data 8 own;
  Binary { subtype = 0; data = Bytes.unsafe_to_string data }

let first_id time = id_with time 0L
let new_id time = id_with time (Int64.of_string ("0x" ^ String.sub (Id.object_id ()) 8 16))
let part_of at = function Bson.Binary { data; _ } when String.length data = 16 -> String.get_int64_be data at | _ -> 0L
let time_of id = Int64.logxor (part_of 0 id) Int64.min_int
let own_of = part_of 8

let earlier time n = let t = Int64.sub time n in if t > time then Int64.min_int else t
let later time n = let t = Int64.add time n in if t < time then Int64.max_int else t

let rounded (series : Kind.series) time =
  let every = Int64.of_int (1000 * Kind.rounding series.span) in
  let over = Int64.rem time every in
  earlier time (if over < 0L then Int64.add over every else over)

let span (series : Kind.series) = Int64.of_int (1000 * Kind.seconds series.span)

(* Two dates can be further apart than a number says. *)
let has_time_for series t time =
  let from = time_of t.id in
  let far = Int64.sub time from in
  from <= time && far >= 0L && far < span series

(* ---- measurements ------------------------------------------------------------------------------------ *)

let rec by_name : Bson.t -> Bson.t = function
  | Document fields -> Document (List.stable_sort (fun (a, _) (b, _) -> String.compare a b) (List.map (fun (name, v) -> (name, by_name v)) fields))
  | Array l -> Array (List.map by_name l)
  | v -> v

let meta_of (series : Kind.series) doc = Option.map by_name (Option.bind series.meta (Bson.get doc))

let measurement (series : Kind.series) doc =
  match Bson.get doc series.time with
  | Some (Date time as date) ->
    (* a second time is not left out: it is refused with all that is there twice *)
    let is_own (name, v) = (name <> series.time || v != date) && Some name <> series.meta in
    let fields = (series.time, date) :: List.filter is_own (Bson.fields doc) in
    { time; fields; encoded = Limits.encode Insert (Document fields) }
  | _ -> Refused.refuse 2 "'%s' must be present and contain a valid BSON UTC datetime value" series.time

(* ---- what is in it ---------------------------------------------------------------------------------- *)

type kind = Number | Date | Id | Other

let kind_of : Bson.t -> kind = function
  | Int _ | Int64 _ -> Number
  | Float f -> if Float.is_nan f then Other else Number
  | Date _ -> Date
  | Object_id _ -> Id
  | _ -> Other

let can_be_compared v = kind_of v <> Other
let is_full t = t.count >= most
let has_room t m = t.count = 0 || ((not (is_full t)) && String.length t.columns + String.length m.encoded <= most_bytes)
let takes series t m = has_time_for series t m.time && has_room t m

let widen ~row range v =
  if range.row = row then Refused.refuse 12602102 "Measurements with duplicate field names cannot be stored in timeseries collections";
  range.row <- row;
  let kind = kind_of v in
  if kind = Other || kind <> kind_of range.least then begin range.least <- Null; range.greatest <- Null end
  else begin
    if Bson.compare v range.least < 0 then range.least <- v;
    if Bson.compare v range.greatest > 0 then range.greatest <- v
  end

(* The fields come in the same order in nearly all of them. *)
let widen_all known ~row ranges measurement =
  let added = ref [] in
  let rec go likely fields =
    match (fields, likely) with
    | [], _ -> ()
    | (name, v) :: fields, (expected, range) :: likely when String.equal expected name -> widen ~row range v; go likely fields
    | (name, v) :: fields, _ ->
      (match Hashtbl.find_opt known name with
       | Some range -> widen ~row range v
       | None ->
         let v = if can_be_compared v then v else Bson.Null in
         let range = { least = v; greatest = v; row } in
         Hashtbl.add known name range;
         added := (name, range) :: !added);
      go likely fields
  in
  go ranges measurement;
  match !added with [] -> ranges | added -> ranges @ List.rev added

let begun ~id meta = { id; meta; count = 0; ranges = []; columns = "" }

let add t measurements =
  let ranges = List.map (fun (name, range) -> (name, { range with row = -1 })) t.ranges in
  let known = Hashtbl.of_seq (List.to_seq ranges) in
  let _, ranges = List.fold_left (fun (row, ranges) m -> (row + 1, widen_all known ~row ranges m.fields)) (0, ranges) measurements in
  let columns = Burrow_raw.Columns.append t.columns ~rows:t.count (List.map (fun m -> m.encoded) measurements) in
  { t with count = t.count + List.length measurements; ranges; columns }

(* In columns they take far less than by themselves, so there is room for more after each time. *)
let rec fill series t measurements =
  let rec take n bytes taken = function
    | m :: rest when has_time_for series t m.time && (n = 0 || (n < most && bytes + String.length m.encoded <= most_bytes)) ->
      take (n + 1) (bytes + String.length m.encoded) (m :: taken) rest
    | rest -> (List.rev taken, rest)
  in
  match take t.count (String.length t.columns) [] measurements with [], rest -> (t, rest) | taken, rest -> fill series (add t taken) rest

(* ---- in the log ---------------------------------------------------------------------------------------- *)

let rows meta measurements =
  let given = Option.fold ~none:[] ~some:(fun meta -> [ ("meta", meta) ]) meta in
  Bson.Document (given @ [ ("rows", Bson.Array (List.map (fun m -> Bson.Document m.fields) measurements)) ])

(* ---- on disk ----------------------------------------------------------------------------------------- *)

let user_defined = 0x80

let document t =
  let all of_ = Bson.Document (List.map (fun (name, range) -> (name, of_ range)) t.ranges) in
  let control = Bson.doc [ ("count", Int t.count); ("min", all (fun r -> r.least)); ("max", all (fun r -> r.greatest)) ] in
  let meta = Option.fold ~none:[] ~some:(fun meta -> [ ("meta", meta) ]) t.meta in
  Bson.Document ([ ("_id", t.id); ("control", control) ] @ meta @ [ ("data", Binary { subtype = user_defined; data = t.columns }) ])

let part of_ name = Option.value ~default:Bson.Null (Bson.get of_ name)

(* A few bytes can stand for a long text in very many rows. *)
let count_in doc = match Bson.get_int (part doc "control") "count" with Some n when n < 0 || n > most -> raise Store.Damaged | n -> Option.value ~default:0 n

let%fixture number what expected got = Hunt_unit.check_eq what ~show:string_of_int ~expected ~got

let%test_unit "a bucket that says it has more than fit into one is damaged" =
  let says n = count_in (Bson.doc [ ("control", Bson.doc [ ("count", Bson.int n) ]) ]) in
  number "a full one" 1000 (says 1000);
  List.iter (fun n -> Hunt_unit.check_raises (string_of_int n) (( = ) Store.Damaged) (fun () -> says n)) [ 1001; 1 lsl 20; -1 ]

let of_document doc =
  let bounds name = match part (part doc "control") name with Document l -> l | _ -> [] in
  let least = bounds "min" and greatest = bounds "max" in
  if List.compare_lengths least greatest <> 0 then raise Store.Damaged;
  { id = part doc "_id";
    meta = Bson.get doc "meta";
    count = count_in doc;
    ranges = List.map2 (fun (name, least) (_, greatest) -> (name, { least; greatest; row = -1 })) least greatest;
    columns = (match part doc "data" with Binary { data; _ } -> data | _ -> "") }

let%test_unit "a bucket that is damaged says so" =
  let read ~least ~greatest = of_document (Bson.doc [ ("_id", Bson.int 1); ("control", Bson.doc [ ("count", Bson.int 1); ("min", Bson.doc least); ("max", Bson.doc greatest) ]) ]) in
  Hunt_unit.check "one that is well" (List.length (read ~least:[ ("t", Bson.int 1); ("x", Bson.int 1) ] ~greatest:[ ("t", Bson.int 2); ("x", Bson.int 3) ]).ranges = 2);
  Hunt_unit.check_raises "one without a greatest value" (( = ) Store.Damaged) (fun () -> read ~least:[ ("t", Bson.int 1); ("x", Bson.int 1) ] ~greatest:[ ("t", Bson.int 2) ])

let with_rows series id before rows =
  let t = match before with Some doc -> of_document doc | None -> begun ~id (Bson.get rows "meta") in
  let added = List.map (measurement series) (Option.value ~default:[] (Bson.get_list rows "rows")) in
  (add t added, added)

let common (series : Kind.series) = Option.map (fun name -> ("meta", name)) series.meta
let packed series ~rows : Burrow_raw.Columns.packed = { rows; columns = "data"; common = common series }
let for_calculating series = Burrow_raw.Buckets.make ~control:"control" ~count:"count" ~columns:"data" ?common:(common series)
