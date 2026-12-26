open Query

(* ---- the least and the greatest of a field --------------------------------------------------------------- *)

(* That of objects is an object with the least of each of their fields, and that of arrays an array. *)
type range = Values of { mutable least : Bson.t; mutable greatest : Bson.t } | Parts of { in_array : bool; ranges : ranges }
and ranges = { by_name : (string, range) Hashtbl.t; mutable names : string list  (* the last one first *) }

let no_ranges () = { by_name = Hashtbl.create 8; names = [] }

let parts : Bson.t -> (bool * (string * Bson.t) list) option = function
  | Document fields -> Some (false, fields)
  | Array l -> Some (true, List.mapi (fun i v -> (string_of_int i, v)) l)
  | _ -> None

(* A mongod wants all values of a field to be of one type, and so on in what they consist of. *)
let rec fits range v =
  match (range, parts v) with
  | Values { least; _ }, None -> Bson.type_rank least = Bson.type_rank v
  | Parts { in_array; ranges }, Some (is_array, fields) -> in_array = is_array && all_fit ranges fields
  | Values _, Some _ | Parts _, None -> false

and all_fit ranges fields = List.for_all (fun (name, v) -> match Hashtbl.find_opt ranges.by_name name with Some range -> fits range v | None -> true) fields

let rec widen compare range v =
  match (range, parts v) with
  | Values range, _ ->
    if compare v range.least < 0 then range.least <- v;
    if compare v range.greatest > 0 then range.greatest <- v
  | Parts { ranges; _ }, Some (_, fields) -> List.iter (widen_all compare ranges) fields
  | Parts _, None -> ()

and widen_all compare ranges (name, v) =
  match Hashtbl.find_opt ranges.by_name name with
  | Some range -> widen compare range v
  | None ->
    let range = match parts v with Some (in_array, _) -> Parts { in_array; ranges = no_ranges () } | None -> Values { least = v; greatest = v } in
    Hashtbl.add ranges.by_name name range;
    ranges.names <- name :: ranges.names;
    widen compare range v

type bound = Least | Greatest

let rec bound which : range -> Bson.t = function
  | Values { least; greatest } -> ( match which with Least -> least | Greatest -> greatest)
  | Parts { in_array; ranges } -> let fields = bounds which ranges in if in_array then Array (List.map snd fields) else Document fields

and bounds which ranges = List.rev_map (fun name -> (name, bound which (Hashtbl.find ranges.by_name name))) ranges.names

(* ---- making them ------------------------------------------------------------------------------------------ *)

(* as in a mongod, which has no limit of its own for what comes in as a bucket *)
let most_bytes = 125 * 1024

type growing = { from : int64; ranges : ranges; columns : (string, (string * Bson.t) list ref) Hashtbl.t; mutable count : int; mutable bytes : int }

let has_room from size fields t = t.from = from && t.bytes + size <= most_bytes && all_fit t.ranges fields

(* of a field that is there twice the first one *)
let add compare size fields t =
  let place = string_of_int t.count in
  let enters (name, v) =
    match Hashtbl.find_opt t.columns name with
    | Some { contents = (last, _) :: _ } when last == place -> false
    | Some column -> column := (place, v) :: !column; true
    | None -> Hashtbl.add t.columns name (ref [ (place, v) ]); true
  in
  List.iter (widen_all compare t.ranges) (List.filter enters fields);
  t.count <- t.count + 1;
  t.bytes <- t.bytes + size

(* The first four bytes are the seconds, as far as they go. The others are those of our own bucket, but for the random ones if this is not
   the first that is made of it. *)
let id_of id ~nth from =
  let own = Int64.add (Bucket.own_of id) (Int64.shift_left (Int64.of_int nth) 24) in
  Bson.Object_id (Printf.sprintf "%08lx%016Lx" (Int64.to_int32 (Int64.div from 1000L)) own)

let document (series : Kind.series) id meta nth t =
  let least = List.map (fun (name, v) -> if name = series.time then (name, Bson.Date t.from) else (name, v)) (bounds Least t.ranges) in
  let control = Bson.doc [ ("version", Int 1); ("min", Document least); ("max", Document (bounds Greatest t.ranges)) ] in
  let column name = (name, Bson.Document (List.rev !(Hashtbl.find t.columns name))) in
  let given = Option.fold ~none:[] ~some:(fun meta -> [ ("meta", meta) ]) meta in
  Bson.Document ([ ("_id", id_of id ~nth t.from); ("control", control) ] @ given @ [ ("data", Bson.Document (List.rev_map column t.ranges.names)) ])

let made (series : Kind.series) ?collation ~id meta measurements =
  let compare = Collation.compare collation and begun = Bucket.time_of id in
  (* A mongod counts on it that none reaches over two such spans. Ours are from an earlier one if that was changed. *)
  let from fields =
    match (series.span, List.assoc_opt series.time fields) with
    | Every _, Some (Bson.Date time) -> Int64.max begun (Bucket.rounded series time)
    | _ -> begun
  in
  let put all doc =
    let fields = List.filter (fun (name, _) -> Some name <> series.meta) (Bson.fields doc) in
    let size = Codec.length (Document fields) and from = from fields in
    match List.find_opt (has_room from size fields) all with
    | Some t -> add compare size fields t; all
    | None ->
      let t = { from; ranges = no_ranges (); columns = Hashtbl.create 8; count = 0; bytes = 0 } in
      add compare size fields t;
      t :: all
  in
  List.mapi (document series id meta) (List.rev (List.fold_left put [] measurements))

let%fixture series ?(span = Kind.Seconds) () = match Kind.series ~meta:"m" ~span "t" with Series series -> series | _ -> assert false
let%fixture begun = 1_699_999_980_000L
let%fixture id () = Bucket.id_with begun 0x1122334455667788L
let%fixture at n = Bson.Date (Int64.add begun (Int64.of_int (1000 * n)))
let%fixture measured n fields = Bson.doc (("t", at n) :: fields)
let%fixture made_of_raw_buckets ?span ?collation docs = made (series ?span ()) ?collation ~id:(id ()) (Some (Bson.int 7)) docs
let%fixture is what expected got = Hunt_unit.check_eq what ~show:Bson.to_string ~equal:Bson.same ~expected ~got
let%fixture get path doc = List.fold_left (fun v name -> Option.value ~default:Bson.Null (Bson.get v name)) doc (String.split_on_char '.' path)

(* the buckets that these values of a field are in, each with its least and its greatest *)
let%fixture bounds_of_raw_buckets ?collation values =
  let bucket doc = Bson.array [ get "control.min.v" doc; get "control.max.v" doc ] in
  Bson.array (List.map bucket (made_of_raw_buckets ?collation (List.mapi (fun n v -> measured n [ ("v", v) ]) values)))

let%test_unit "the least and the greatest" =
  let o fields = Bson.doc fields and nan = Bson.Float nan in
  let is what values expected = is what (Bson.array (List.map Bson.array expected)) (bounds_of_raw_buckets values) in
  is "of numbers of any kind" [ Bson.int 3; Float 2.5; Int64 7L; Decimal128 "1.5" ] [ [ Decimal128 "1.5"; Int64 7L ] ];
  is "one that is none" [ Bson.int 1; nan ] [ [ nan; Bson.int 1 ] ];
  let ab a b = o [ ("a", Bson.int a); ("b", Bson.int b) ] in
  is "of objects, by their fields" [ ab 1 2; ab 2 1 ] [ [ ab 1 1; ab 2 2 ] ];
  is "some of which have others" [ o []; o [ ("a", Bson.int 1) ]; o [ ("b", Bson.int 2) ] ] [ [ ab 1 2; ab 1 2 ] ];
  is "of arrays, by their places" [ Bson.array [ Bson.int 1; Bson.int 5 ]; Bson.array [ Bson.int 2 ]; Bson.array [ Bson.int 0; Bson.int 7; Bson.int 9 ] ] [ [ Bson.array [ Bson.int 0; Bson.int 5; Bson.int 9 ]; Bson.array [ Bson.int 2; Bson.int 7; Bson.int 9 ] ] ];
  is "types apart" [ Bson.int 1; Bson.str "x"; Bson.int 2; Null; Bson.str "a" ] [ [ Bson.int 1; Bson.int 2 ]; [ Bson.str "a"; Bson.str "x" ]; [ Null; Null ] ];
  let a v = o [ ("a", v) ] in
  is "however deep they are" [ a (Bson.int 1); a (Bson.array []); a (Bson.int 0) ] [ [ a (Bson.int 0); a (Bson.int 1) ]; [ a (Bson.array []); a (Bson.array []) ] ]

let%fixture number what expected got = Hunt_unit.check_eq what ~show:string_of_int ~expected ~got

let%test_unit "where one is not enough" =
  let large = List.init 20 (fun n -> measured n [ ("v", Bson.str (String.make 20_000 'x')) ]) in
  let buckets = made_of_raw_buckets large in
  number "large measurements" 4 (List.length buckets);
  number "have ids of their own" 4 (List.length (List.sort_uniq compare (List.map (get "_id") buckets)));
  is "which are the same each time" (Bson.array buckets) (Bson.array (made_of_raw_buckets large));
  let of_an_hour = made_of_raw_buckets ~span:(Every 3600) (List.init 3 (fun n -> measured (n * 3000) [])) in
  is "none reaches over the end of a span that is always the same" (Bson.array [ at 0; Date 1_700_002_800_000L ])
    (Bson.array (List.map (get "control.min.t") of_an_hour))

(* ---- reading them ------------------------------------------------------------------------------------------- *)

type t = { id : Bson.t; meta : Bson.t option; measurements : Bson.t list }

let no fmt = Printf.ksprintf (Refused.refuse 121 "BadValue: %s") fmt
let part of_ name = Option.value ~default:Bson.Null (Bson.get of_ name)

(* A few compressed bytes can stand for very many values. A mongod by itself puts a tenth of this into one bucket. *)
let most_measurements = 10_000
let most_values = 1_000_000

(* the values with their places, which a mongod compresses *)
let column name ~most ~left : Bson.t -> (string * Bson.t) list = function
  | Document values -> values
  | Binary { subtype = 7; data } -> (
    match Raw_column.read ~most:(min most !left) data with
    | values ->
      left := !left - List.length values;
      List.concat (List.mapi (fun i v -> match v with Some v -> [ (string_of_int i, v) ] | None -> []) values)
    | exception Raw_column.Unknown -> no "the field 'data.%s' is compressed in a way that is not known here" name)
  | _ -> no "the field 'data.%s' has to be an object or compressed" name

let read (series : Kind.series) doc =
  let control = part doc "control" and data = part doc "data" and left = ref most_values in
  (match Bson.get_int control "version" with Some (1 | 2 | 3) -> () | _ -> no "Invalid value for 'control.version'. Expected 1, 2, or 3");
  let own = match part doc "_id" with Object_id id -> Int64.of_string ("0x" ^ String.sub id 8 16) | _ -> no "wrong type for field (_id)" in
  let from = match part (part control "min") series.time with Date from -> from | _ -> no "the field 'control.min.%s' has to be a date" series.time in
  let is_date = function _, Bson.Date _ -> true | _ -> false in
  let times = column series.time ~most:most_measurements ~left (part data series.time) in
  if not (List.for_all is_date times) then no "the field 'data.%s' has to have dates" series.time;
  let meta = Bson.get doc "meta" in
  if series.meta = None && meta <> None then no "there is a 'meta', and the time series has no metaField";
  let places = Hashtbl.create 1000 and rows = Array.make (List.length times) [] in
  List.iteri (fun i (place, _) -> Hashtbl.replace places place i) times;
  let enter name (place, v) =
    match Hashtbl.find_opt places place with Some i -> rows.(i) <- (name, v) :: rows.(i) | None -> no "a value of '%s' has no time" name
  in
  List.iter (fun (name, values) -> if name <> series.time then List.iter (enter name) (column name ~most:(List.length times) ~left values)) (List.rev (Bson.fields data));
  let measurements = List.mapi (fun i (_, time) -> Bson.Document ((series.time, time) :: rows.(i))) times in
  { id = Bucket.id_with from own; meta = Option.map Bucket.by_name meta; measurements }

let%test_unit "one bucket" =
  let values = [ Some (Bson.int 2); None; Some (Bson.Float 1.5) ] in
  let docs = List.mapi (fun n v -> measured (n + 1) (Option.fold ~none:[] ~some:(fun v -> [ ("v", v) ]) v)) values in
  let bounds t v = Bson.doc [ ("t", t); ("v", v) ] in
  let expected =
    Bson.doc [ ("_id", Bson.oid "6553f0ec1122334455667788");
        ("control", Bson.doc [ ("version", Bson.int 1); ("min", bounds (at 0) (Float 1.5)); ("max", bounds (at 3) (Bson.int 2)) ]); ("meta", Bson.int 7);
        ("data", Bson.doc [ ("t", Bson.doc [ ("0", at 1); ("1", at 2); ("2", at 3) ]); ("v", Bson.doc [ ("0", Bson.int 2); ("2", Float 1.5) ]) ]) ]
  in
  is "as a mongod has it" (Bson.array [ expected ]) (Bson.array (made_of_raw_buckets docs));
  let read = read (series ()) expected in
  is "its measurements" (Bson.array docs) (Bson.array read.measurements);
  is "its meta" (Bson.int 7) (Option.get read.meta);
  is "and its id is ours again" (id ()) read.id
