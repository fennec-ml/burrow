(* What was packed into columns comes back. *)
open Support

let bucket ~rows ?common columns = d ([ ("rows", Bson.Int rows); ("data", Binary { subtype = 0; data = columns }) ] @ match common with Some v -> [ ("same", v) ] | None -> [])

(* what [f] does with them, before they are gone *)
let unpacked ?common ?only ?test ~rows columns f =
  with_table (fun txn table ->
      L.put txn table "b" (Codec.encode (bucket ~rows ?common columns));
      let area = Columns.area () and raw = List.hd (all txn table ()) in
      let packed = { Columns.rows; columns = "data"; common = Option.map (fun _ -> ("same", "sensor")) common } in
      let found = f (Columns.documents area raw packed ?only (Option.map Query.Matcher.test test)) in
      Columns.close area;
      found)

let pack docs = Columns.append "" ~rows:0 (List.map Codec.encode docs)

let rec in_pieces columns ~rows = function
  | [] -> columns
  | docs ->
    let n = 1 + Random.int 40 in
    let now = List.filteri (fun i _ -> i < n) docs and later = List.filteri (fun i _ -> i >= n) docs in
    in_pieces (Columns.append columns ~rows (List.map Codec.encode now)) ~rows:(rows + List.length now) later

(* their order is that of the columns, and of two with the same name the first counts *)
let sorted doc =
  let once = List.fold_left (fun known (name, v) -> if List.mem_assoc name known then known else (name, v) :: known) [] (Bson.fields doc) in
  Bson.Document (List.sort compare once)

let decoded = List.map Raw.decode
let stored = List.map (fun doc -> Codec.decode (Codec.encode doc))
let kept wanted doc = Bson.Document (List.filter (fun (name, _) -> List.mem name wanted) (Bson.fields doc))

let%test_unit "documents of any kind come back, however they came in" =
  Random.init 1;
  for _ = 1 to 60 do
    let docs = List.init (Random.int 200) (fun _ -> Random_bson.document 3) in
    let columns = in_pieces "" ~rows:0 docs and rows = List.length docs in
    List.iter2 (fun doc got -> same "all of it" ~expected:(sorted doc) ~got:(sorted got)) (stored docs) (unpacked ~rows columns decoded);
    let wanted = [ "a"; "k"; "eighty88" ] in
    List.iter2 (fun doc got -> same "some fields" ~expected:(sorted (kept wanted doc)) ~got:(sorted got)) (stored docs) (unpacked ~rows ~only:wanted columns decoded)
  done

let without name doc = Bson.Document (List.remove_assoc name (Bson.fields doc))
let numbers l = List.map (fun v -> d [ ("n", v) ]) l

let%test_unit "numbers come back as they were, whatever is before them" =
  let ends = [ Bson.Int64 Int64.max_int; Int64 Int64.min_int; Int64 (-1L); Int64 0L; Date Int64.min_int; Date Int64.max_int; Timestamp { t = 0xffffffff; i = 0xffffffff } ] in
  let small = [ Bson.Int 0; Int 1; Int (-0x80000000); Int 0x7fffffff; Bool true; Bool false; Bool false ] in
  let doubles = [ 0.; -0.; 20.5; 21.; 21.25; nan; infinity; neg_infinity; 1. /. 3.; 0.1; 1e300; 5e-324; 4503599627370497.; 0.00000001; 123456789.12345678 ] in
  let among = [ Bson.Float 20.5; Int 20; Int 21; Float 21.5; Float 22.5; Int 23; Int64 24L; Float 24.5; Int (-0x80000000); Int 0x7fffffff; Float 0.25; Int 7 ] in
  let ids = List.map (fun s -> Bson.Object_id s) [ String.make 24 '0'; String.make 24 'f'; "65a1b2c3d4e5f60718293a4b"; "65a1b2c3d4e5f60718293a4c"; "65a1b2c4d4e5f60718000000"; "65a1b2c4d4e5f607180000ff" ] in
  let all = ends @ small @ List.map (fun f -> Bson.Float f) doubles @ among @ ids in
  Random.init 2;
  let mixed = List.init 3000 (fun _ -> List.nth all (Random.int (List.length all))) in
  List.iter
    (fun values ->
      let docs = numbers values in
      List.iter2 (fun expected got -> check (show expected ^ " and not " ^ show got) (Codec.encode expected = Codec.encode got)) docs
        (unpacked ~rows:(List.length docs) (pack docs) decoded))
    [ all; List.rev all; mixed ]

let measurement n =
  let v = Float.round (2000. +. (sin (float_of_int n /. 50.) *. 1000.)) /. 100. in
  d [ ("t", Date (Int64.of_int (1_700_000_000_000 + (60_000 * n)))); ("sensor", String "a"); ("v", if Float.is_integer v then Int (int_of_float v) else Float v);
      ("state", String (if n mod 100 < 90 then "fine" else "warm")); ("_id", Object_id (Printf.sprintf "%08x%010x%06x" (1_700_000_000 + (n / 10)) 77 (n * 100))) ]

let%test_unit "a measurement takes three bytes" =
  let docs = List.init 1000 measurement in
  let columns = pack (List.map (without "sensor") docs) in
  check (Printf.sprintf "%d bytes for a thousand" (String.length columns)) (String.length columns < 3000);
  let again = unpacked ~rows:1000 ~common:(String "a") columns decoded in
  List.iter2 (fun expected got -> same "in the order of their fields" ~expected ~got) docs again

let%test_unit "only what is asked for is made a document" =
  let docs = List.init 1000 measurement in
  let columns = pack (List.map (without "sensor") docs) and test = Query.Matcher.compile (d [ ("v", d [ ("$gt", Bson.Int 29) ]); ("sensor", String "a") ]) in
  let expected = List.filter (Query.Matcher.matches test) docs in
  check "some of them" (expected <> [] && List.length expected < 500);
  let got = unpacked ~rows:1000 ~common:(String "a") ~test columns decoded in
  check_eq "how many" ~show:string_of_int ~expected:(List.length expected) ~got:(List.length got);
  List.iter2 (fun expected got -> same "that match" ~expected ~got) expected got;
  let got = unpacked ~rows:1000 ~common:(String "a") ~only:[ "sensor"; "v" ] ~test columns decoded in
  List.iter2 (fun expected got -> same "with some fields" ~expected:(sorted (kept [ "sensor"; "v" ] expected)) ~got:(sorted got)) expected got

let%test_unit "damaged columns do no harm" =
  Random.init 3;
  for _ = 1 to 400 do
    let docs = if Random.bool () then List.init 30 measurement else List.init 30 (fun _ -> Random_bson.document 2) in
    let columns = Bytes.of_string (pack docs) in
    for _ = 0 to Random.int 6 do
      if Bytes.length columns > 0 then Bytes.set_uint8 columns (Random.int (Bytes.length columns)) (Random.int 256)
    done;
    let columns = Bytes.sub_string columns 0 (Random.int (1 + Bytes.length columns)) in
    let looked_at = List.map (fun raw -> match Raw.decode raw with _ -> 1 | exception (Codec.Malformed _ | Invalid_argument _) -> 0) in
    ignore (unpacked ~rows:40 columns looked_at);
    ignore (Columns.append columns ~rows:30 (List.map Codec.encode docs))
  done

let () = exit (run ())
