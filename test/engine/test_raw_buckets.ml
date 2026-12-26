(* The buckets of a time series as a mongod has them: made of our own, and taken apart again. What a mongod says to them is in ../conformance/buckets.txt. *)
open Support
let begun = 1_699_999_980_000L
let number what expected got = check_eq what ~show:string_of_int ~expected ~got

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
