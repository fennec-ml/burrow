(* Calculations with what lies in columns, against those of OCaml with the documents that come out of them. *)
open Support
open Test_fronts
open Test_calculate

let empty = d []

(* some documents as a bucket: what the first of them has by this name is there once, for all of them *)
let bucket ?common docs =
  let same = Option.bind common (fun name -> Option.map (fun v -> (name, v)) (List.find_map (fun doc -> Bson.get doc name) docs)) in
  let own = match common with None -> docs | Some common -> List.map (fun doc -> Bson.Document (List.remove_assoc common (Bson.fields doc))) docs in
  let encoded = List.map Codec.encode own in
  let columns = Columns.append "" ~rows:0 encoded in
  d ([ ("control", d [ ("count", Bson.Int (List.length docs)) ]); ("data", Binary { subtype = 0; data = columns }) ] @ match same with Some (_, v) -> [ ("meta", v) ] | None -> [])

let rec in_buckets ?common most = function
  | [] -> []
  | docs ->
    let n = 1 + Random.int most in
    let now = List.filteri (fun i _ -> i < n) docs and later = List.filteri (fun i _ -> i >= n) docs in
    bucket ?common now :: in_buckets ?common most later

let common_of = Option.map (fun name -> ("meta", name))
let series ?common ?maybe ?surely ?only () = Buckets.make ~control:"control" ~count:"count" ~columns:"data" ?common:(common_of common) ?maybe ?surely ?only ()

(* the documents that are in there *)
let measured ?common txn table =
  let area = Columns.area () in
  let of_bucket raw =
    let rows = match Bson.get (Raw.decode raw) "control" with Some control -> Option.get (Bson.get_int control "count") | None -> 0 in
    List.map Raw.decode (Columns.documents area raw { rows; columns = "data"; common = common_of common } None)
  in
  Fun.protect ~finally:(fun () -> Columns.close area) (fun () -> List.concat_map of_bucket (all txn table ()))

let outcome ?collation ?(matches = fun _ -> true) ?common asked source =
  let t = Calculate.begin_ ?collation ~series:(series ?common ()) ~matches:(fun raw -> matches (Raw.decode raw)) asked in
  Fun.protect ~finally:(fun () -> odd := !odd + Calculate.odd t; Calculate.close t) (fun () -> source t; documents_of t)

let from txn table t =
  match Random.int 3 with
  | 0 -> Calculate.give t (all txn table ())
  | 1 -> passing txn (List.map Raw.document (all txn table ())) t
  | _ -> scanned txn table t

let%test_unit "random stages and groups of what is in columns" =
  Random.init 71;
  odd := 0;
  let groups = ref 0 and failed = ref 0 and same_failure = ref 0 and known = ref 0 in
  with_table (fun txn table ->
      for round = 1 to 3000 do
        let vars = vars (Random_bson.pick (None :: None :: None :: collations)) in
        let selector = if Random.int 3 = 0 then empty else Random_expressions.selector [] 2 and stages = Random_expressions.stages () in
        match (Query.Matcher.compile ~vars selector, Query.Aggregate.compile ~vars stages) with
        | exception Query.Refused.Refused _ -> ()
        | selected, pipeline -> (
          let common = Random_bson.pick [ None; Some "o"; Some "s"; Some "items"; Some "n" ] in
          let docs = Random_expressions.documents (match round mod 200 with 0 -> 3000 | 1 -> 900 | _ -> 1 + Random.int 60) in
          let answers doc = Result.is_ok (run pipeline [ doc ]) in
          let docs = if Random.int 5 = 0 then docs else List.filter answers docs in
          let docs = List.filter (fun doc -> match Query.Matcher.matches selected doc with _ -> true | exception Query.Refused.Refused _ -> false) docs in
          L.clear txn table;
          fill txn table (in_buckets ?common (Random_bson.pick [ 1; 20; 3000 ]) docs);
          let docs = List.filter (Query.Matcher.matches selected) (measured ?common txn table) in
          let front, by, _ = Option.get (Query.Aggregate.grouping pipeline) in
          let test = if selector = empty then None else Some (Raw.test selected) in
          match Query.Calculation.of_grouping ?collation:vars.collation ?test ~front by with
          | None -> ()
          | Some asked -> (
            incr known;
            let what = Printf.sprintf "%s, %s" (show selector) (String.concat ", " (List.map show stages)) in
            let got = answer (fun () -> behind pipeline (outcome ?collation:vars.collation ~matches:(Query.Matcher.matches selected) ?common asked (from txn table))) in
            match (run pipeline docs, got) with
            | Ok expected, Ok got -> groups := !groups + List.length got; same what ~expected:(Array expected) ~got:(Array got)
            | Error expected, Error got -> incr failed; if expected = got then incr same_failure
            | Ok _, Error code -> fail (Printf.sprintf "%s: C refuses it with %d" what code)
            | Error code, Ok _ -> fail (Printf.sprintf "%s: C does not refuse it with %d" what code)))
      done);
  check
    (Printf.sprintf "%d groups, %d values that C does not know, %d calculations, %d that fail, %d of them with the same number" !groups !odd !known !failed !same_failure)
    (!groups > 1000 && !odd > 3000 && !known > 1000 && !failed > 50 && !same_failure > !failed * 9 / 10)

(* What OCaml knows of a bucket for sure is not asked of its measurements, and what cannot be is not looked for. *)
let%test_unit "buckets of which none counts, or all" =
  let doc n = d [ ("n", Bson.Int n); ("k", Int (n mod 3)); ("s", Bson.str (string_of_int (n mod 7))) ] in
  let of_bucket n = match bucket (List.init 100 (fun k -> doc ((100 * n) + k))) with Document fields -> d (("n", Bson.Int n) :: fields) | _ -> empty in
  let test json = Raw.test (Query.Matcher.compile (Ejson.of_string json)) in
  with_table (fun txn table ->
      fill txn table (List.init 50 of_bucket);
      let ask series =
        let test = test {|{"n": {"$gte": 1250, "$lt": 3770}}|} in
        let _, by = surely (compiled (stages {|[{"$group": {"_id": "$k", "n": {"$sum": "$n"}, "all": {"$sum": 1}}}]|})) in
        let t = Calculate.begin_ ~series ~matches:(fun _ -> false) (of_group ~test by) in
        Fun.protect ~finally:(fun () -> Calculate.close t) (fun () -> scanned txn table t; (documents_of t, Calculate.arrived t, Calculate.opened t))
      in
      let all, n, opened = ask (series ()) in
      check "each is opened, and those that count are found" (n = 2520 && opened = 50);
      let some, n, opened = ask (series ~maybe:(test {|{"n": {"$gte": 12, "$lte": 37}}|}) ~surely:(test {|{"n": {"$gt": 12, "$lt": 37}}|}) ()) in
      check "only those that can have some" (n = 2520 && opened = 26);
      same "the same" ~expected:(Array all) ~got:(Array some);
      (* these are wrong, and so it shows that nobody looks *)
      let _, n, _ = ask (series ~surely:(test {|{"n": 0}|}) ()) in
      check "all of the first one count" (n = 2620))

let%test_unit "others help, and it comes to the same" =
  Random.init 73;
  let shared = ref 0 in
  let of_place n = List.init (1 + Random.int 40) (fun k -> d [ ("t", Bson.Date (Int64.of_int ((60_000 * n) + (250 * k)))); ("m", d [ ("room", Bson.Int (n mod 17)) ]); ("x", Float (Random.float 100.)); ("y", Int (Random.int 9)) ]) in
  let buckets = List.init 9000 (fun n -> Codec.encode (bucket ~common:"m" (of_place n))) in
  let asked =
    [ {|[{"$group": {"_id": "$m.room", "n": {"$sum": 1}, "x": {"$sum": "$x"}, "least": {"$min": "$x"}}}]|};
      {|[{"$group": {"_id": {"$dateTrunc": {"date": "$t", "unit": "hour"}}, "x": {"$avg": "$x"}, "last": {"$last": "$y"}}}]|};
      {|[{"$match": {"$expr": {"$gt": ["$x", 50]}}}, {"$group": {"_id": {"y": "$y", "r": "$m.room"}, "first": {"$first": "$$ROOT"}, "all": {"$addToSet": "$y"}}}]|} ]
  in
  Test_many.with_tables (Test_many.fill buckets) (fun txn table _ ->
      List.iter
        (fun json ->
          let pipeline = Query.Aggregate.compile (stages json) in
          let ask helpers =
            let t = Calculate.begin_ ~series:(series ~common:"m" ()) ~matches:(fun _ -> true) (Option.get (calculation pipeline)) in
            Fun.protect ~finally:(fun () -> Calculate.close t) (fun () ->
                let scan = Scan.open_ txn ~records:table (how Never) ~at_once:256 [ records table [ everything ] ] in
                Fun.protect ~finally:(fun () -> Scan.close scan) (fun () -> Calculate.follow ~helpers t scan);
                if Calculate.was_shared t then incr shared;
                (List.map Codec.encode (documents_of t), Calculate.arrived t))
          in
          let alone, n = ask 0 in
          for _ = 1 to 3 do check json (ask 5 = (alone, n)) done)
        asked);
  check (Printf.sprintf "others helped with %d of 9" !shared) (!shared = 9)

let%test_unit "a bucket that is damaged fails, or has less" =
  Random.init 79;
  let failed = ref 0 and answered = ref 0 in
  let asked =
    List.map
      (fun json -> Option.get (calculation (Query.Aggregate.compile (stages json))))
      [ {|[{"$group": {"_id": "$s", "n": {"$sum": "$n"}, "m": {"$max": "$m"}, "w": {"$push": "$w"}, "o": {"$first": "$o.p"}}}]|};
        {|[{"$unwind": "$items"}, {"$group": {"_id": "$items.p", "all": {"$addToSet": "$items.t"}}}]|} ]
  in
  with_table (fun txn table ->
      for _ = 1 to 1500 do
        let damaged encoded =
          let b = Bytes.of_string encoded in
          for _ = 0 to Random.int 6 do Bytes.set_uint8 b (4 + Random.int (Bytes.length b - 5)) (match Random.int 3 with 0 -> 255 | 1 -> 0 | _ -> Random.int 256) done;
          Bytes.to_string b
        in
        L.clear txn table;
        fill_encoded txn table (List.map (fun bucket -> damaged (Codec.encode bucket)) (in_buckets ~common:"r" 20 (Random_expressions.documents 30)));
        List.iter
          (fun asked ->
            match outcome ~common:"r" asked (from txn table) with
            | _ -> incr answered
            | exception (Codec.Malformed _ | Query.Refused.Refused _ | L.Error _ | L.Damaged) -> incr failed)
          asked
      done);
  check (Printf.sprintf "%d answers, and %d that fail" !answered !failed) (!answered > 500 && !failed > 50)
