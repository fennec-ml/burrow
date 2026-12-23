(* The buckets of a time series as a mongod has them: made of our own, and taken apart again. What a mongod says to them is in ../conformance/buckets.txt. *)
open Support

let series ?(span = Kind.Seconds) () = match Kind.series ~meta:"m" ~span "t" with Series series -> series | _ -> assert false
let begun = 1_699_999_980_000L
let id = Bucket.id_with begun 0x1122334455667788L
let at n = Bson.Date (Int64.add begun (Int64.of_int (1000 * n)))
let measured n fields = d (("t", at n) :: fields)
let made ?span ?collation docs = Raw_bucket.made (series ?span ()) ?collation ~id (Some (i 7)) docs
let get path doc = List.fold_left (fun v name -> Option.value ~default:Bson.Null (Bson.get v name)) doc (String.split_on_char '.' path)
let is what expected got = check_eq what ~show:Bson.to_string ~equal:Bson.same ~expected ~got
let number what expected got = check_eq what ~show:string_of_int ~expected ~got

let%test_unit "one bucket" =
  let values = [ Some (i 2); None; Some (Bson.Float 1.5) ] in
  let docs = List.mapi (fun n v -> measured (n + 1) (Option.fold ~none:[] ~some:(fun v -> [ ("v", v) ]) v)) values in
  let bounds t v = d [ ("t", t); ("v", v) ] in
  let expected =
    d [ ("_id", Bson.oid "6553f0ec1122334455667788");
        ("control", d [ ("version", i 1); ("min", bounds (at 0) (Float 1.5)); ("max", bounds (at 3) (i 2)) ]); ("meta", i 7);
        ("data", d [ ("t", d [ ("0", at 1); ("1", at 2); ("2", at 3) ]); ("v", d [ ("0", i 2); ("2", Float 1.5) ]) ]) ]
  in
  is "as a mongod has it" (l [ expected ]) (l (made docs));
  let read = Raw_bucket.read (series ()) expected in
  is "its measurements" (l docs) (l read.measurements);
  is "its meta" (i 7) (Option.get read.meta);
  is "and its id is ours again" id read.id

(* the buckets that these values of a field are in, each with its least and its greatest *)
let bounds ?collation values =
  let bucket doc = l [ get "control.min.v" doc; get "control.max.v" doc ] in
  l (List.map bucket (made ?collation (List.mapi (fun n v -> measured n [ ("v", v) ]) values)))

let%test_unit "the least and the greatest" =
  let o fields = d fields and nan = Bson.Float nan in
  let is what values expected = is what (l (List.map l expected)) (bounds values) in
  is "of numbers of any kind" [ i 3; Float 2.5; Int64 7L; Decimal128 "1.5" ] [ [ Decimal128 "1.5"; Int64 7L ] ];
  is "one that is none" [ i 1; nan ] [ [ nan; i 1 ] ];
  let ab a b = o [ ("a", i a); ("b", i b) ] in
  is "of objects, by their fields" [ ab 1 2; ab 2 1 ] [ [ ab 1 1; ab 2 2 ] ];
  is "some of which have others" [ o []; o [ ("a", i 1) ]; o [ ("b", i 2) ] ] [ [ ab 1 2; ab 1 2 ] ];
  is "of arrays, by their places" [ l [ i 1; i 5 ]; l [ i 2 ]; l [ i 0; i 7; i 9 ] ] [ [ l [ i 0; i 5; i 9 ]; l [ i 2; i 7; i 9 ] ] ];
  is "types apart" [ i 1; s "x"; i 2; Null; s "a" ] [ [ i 1; i 2 ]; [ s "a"; s "x" ]; [ Null; Null ] ];
  let a v = o [ ("a", v) ] in
  is "however deep they are" [ a (i 1); a (l []); a (i 0) ] [ [ a (i 0); a (i 1) ]; [ a (l []); a (l []) ] ]

let%test_unit "where one is not enough" =
  let large = List.init 20 (fun n -> measured n [ ("v", s (String.make 20_000 'x')) ]) in
  let buckets = made large in
  number "large measurements" 4 (List.length buckets);
  number "have ids of their own" 4 (List.length (List.sort_uniq compare (List.map (get "_id") buckets)));
  is "which are the same each time" (l buckets) (l (made large));
  let of_an_hour = made ~span:(Every 3600) (List.init 3 (fun n -> measured (n * 3000) [])) in
  is "none reaches over the end of a span that is always the same" (l [ at 0; Date 1_700_002_800_000L ])
    (l (List.map (get "control.min.t") of_an_hour))

let some_value n : Bson.t =
  match Random.int 9 with
  | 0 -> Null
  | 1 -> String (String.make (Random.int 200) 'x')
  | 2 -> l [ i n; d [ ("a", s "b") ] ]
  | 3 -> l [ s "b" ]
  | 4 -> d [ ("a", if Random.bool () then i n else s "a") ]
  | 5 -> d []
  | 6 -> Date (Int64.of_int n)
  | _ -> Float (float_of_int n /. 8.)

let some_measurement n =
  let own = List.filter_map (fun name -> if Random.int 3 = 0 then None else Some (name, some_value n)) [ "v"; "w"; "a.b"; "data" ] in
  let m = match Random.int 4 with 0 -> [] | 1 -> [ ("m", Bson.Null) ] | k -> [ ("m", d [ ("room", i k) ]) ] in
  d ((("t", Bson.Date (Int64.add begun (Int64.of_int (Random.int 20_000_000)))) :: m) @ (("_id", i n) :: own))

let rec all_raw cursor = match Engine.next cursor 10 with [] when Engine.at_end cursor -> [] | some -> some @ all_raw cursor

let%test_unit "a series is the same after it went through them" =
  Random.init 5;
  with_db ~log:logged (fun db ->
      let make name = let c = Engine.collection db name in Engine.create_collection db c ~kind:(Kind.series ~meta:"m" "t") (); c in
      let c = make "s" and copy = make "copy" in
      let docs = List.init 3000 some_measurement in
      List.iter (function Ok _ -> () | Error e -> raise e) (Engine.insert_many db c docs);
      let buckets = all_raw (Engine.raw_buckets db c) in
      List.iter (Engine.insert_raw db copy) buckets;
      (* which come with their fields in the order of the columns *)
      let found c = List.map (fun doc -> d (List.sort compare (Bson.fields doc))) (Engine.find db ~sort:(d [ ("_id", up) ]) c all) in
      check_docs "every measurement" (found c) (found copy);
      number "each once" 3000 (Engine.count db copy all);
      let is_duplicate = function Query.Refused.Refused (11000, _) -> true | _ -> false in
      check_raises "a bucket does not come in twice" is_duplicate (fun () -> Engine.insert_raw db copy (List.hd buckets));
      let backwards = all_raw (Engine.raw_buckets db ~sort:(d [ ("$natural", down) ]) c) in
      check_docs "backwards" (List.sort Bson.compare buckets) (List.sort Bson.compare backwards))

let () = exit (run ())
