(* Whoever calculates takes the values of a field in every form that a source can give them in, and the answer is the same: see batch.h. *)
open Support

external recode : Query.Path.t array -> int -> Raw.t list -> int list -> bool -> int -> Burrow_raw.Source.t = "burrow_test_recode_all" "burrow_test_recode"
external close : Burrow_raw.Source.t -> int array = "burrow_test_recode_close"

let names = [| "one for all"; "slots"; "codes"; "doubles"; "whole numbers" |]
let given = Array.make 5 0

(* numbers of one kind, a few texts, or anything *)
let value = function
  | 0 -> Bson.Float (float_of_int (Random.int 9) /. 2.)
  | 1 -> Int (Random.int 9)
  | 2 -> if Random.int 5 = 0 then Float (Random_bson.pick [ 0.; -0.; nan; 2.; infinity; 1e300; 0.1 ]) else Int (Random.int 9)
  | 3 -> Int64 (Random_bson.pick [ 9007199254740993L; 5L; 3L; Int64.min_int; Int64.max_int ])
  | 4 -> Date (Int64.of_int (Random.int 9))
  | 5 -> String (Random_bson.pick [ "a"; "b"; "a longer one, of more than eight" ])
  | 6 -> Bool (Random.bool ())
  | _ -> ( match Random_bson.value 1 with Regex _ -> Null | v -> v)

let fields = [ "a"; "b"; "c"; "x.y" ]

(* In a collection the values of a field are mostly alike, and often the documents came in the order of one, so that many of a group follow each other. *)
let documents n =
  let kinds = List.map (fun name -> (name, Random.int 9, Random.int 4)) fields in
  let one _ =
    let its (name, kind, all_there) =
      if all_there = 0 && Random.int 5 = 0 then None else
        let v = value (if Random.int 20 = 0 then 7 else kind) in
        Some (if name = "x.y" then ("x", if Random.int 30 = 0 then Bson.array [ d [ ("y", v) ]; d [ ("y", Null) ] ] else d [ ("y", v) ]) else (name, v))
    in
    d (List.filter_map its kinds)
  in
  let docs = List.init n one and by = Random_bson.pick [ "a"; "b"; "c" ] in
  if Random.int 3 > 0 then docs else List.stable_sort (fun a b -> Option.compare Bson.compare (Query.Path.get a by) (Query.Path.get b by)) docs

let selector () =
  let field () = Random_bson.pick fields and some () = value (Random.int 8) in
  let condition () =
    match Random.int 8 with
    | 0 -> some ()
    | 1 -> d [ ("$in", Bson.array (List.init (Random_bson.pick [ 1; 3; 12 ]) (fun _ -> some ()))) ]
    | 2 -> d [ ("$ne", some ()) ]
    | 3 -> d [ ("$exists", Bool (Random.bool ())) ]
    | 4 -> let a = some () in d [ ("$gte", a); ("$lt", some ()) ]
    | 5 -> d [ ("$not", d [ ("$gt", some ()) ]) ]
    | _ -> d [ (Random_bson.pick [ "$gt"; "$gte"; "$lt"; "$lte"; "$eq" ], some ()) ]
  in
  let one () = d [ (field (), condition ()) ] in
  match Random.int 5 with
  | 0 -> d [ ("$or", Bson.array [ one (); one () ]) ]
  | 1 -> d [ ("$and", Bson.array [ one (); one () ]) ]
  | 2 -> d [ ("$expr", d [ (Random_bson.pick [ "$gt"; "$eq"; "$lte"; "$ne" ], Bson.array [ Bson.str ("$" ^ field ()); d [ ("$literal", some ()) ] ]) ]) ]
  | _ -> one ()

let group () =
  let field () = Bson.str ("$" ^ Random_bson.pick fields) in
  let id = match Random.int 6 with 0 -> Bson.Null | 1 | 2 -> d [ ("p", field ()); ("q", field ()) ] | _ -> field () in
  let of_what kind = if List.mem kind [ "$sum"; "$avg" ] || Random.int 6 > 0 then field () else Bson.str "$$ROOT" in
  let fold n = let kind = Random_bson.pick [ "$sum"; "$avg"; "$min"; "$max"; "$first"; "$last" ] in (Printf.sprintf "f%d" n, d [ (kind, of_what kind) ]) in
  d [ ("$group", d (("_id", id) :: ("n", d [ ("$sum", Bson.int 1) ]) :: List.init (Random.int 5) fold)) ]

let%test_unit "every form of every field, for conditions and groups" =
  Random.init 17;
  let in_c = ref 0 and asked = ref 0 and passed = ref 0 in
  with_table (fun txn table ->
      for round = 1 to 400 do
        let docs = documents (if round mod 4 = 0 then 3000 else 1 + Random.int 60) in
        L.clear txn table;
        List.iteri (fun n doc -> L.put txn table (key n) (Codec.encode doc)) docs;
        let raws = all txn table () in
        for _ = 1 to 6 do
          let vars = vars (Random_bson.pick (None :: None :: None :: collations)) in
          let collation = vars.collation in
          let selector = if Random.int 4 = 0 then d [] else selector () and stage = group () in
          let m = Query.Matcher.compile ~vars selector in
          let pipeline = Query.Aggregate.compile ~vars [ stage ] in
          let by = fst (Option.get (Query.Aggregate.grouping pipeline)) in
          (* some do not count, whatever the test says, and some that pass it are known to *)
          let flags = List.map (fun doc -> if Random.int 9 = 0 then 0 else if Random.int 3 = 0 && Query.Matcher.matches m doc then 3 else 1) docs in
          let matching = List.concat (List.map2 (fun doc flags -> if flags land 1 = 1 && Query.Matcher.matches m doc then [ doc ] else []) docs flags) in
          let compiled, outputs = Option.get (Query.Calculation.of_grouping ?collation ~test:(Raw.test m) by) in
          let source = recode compiled.fields compiled.deciding raws flags (Random.bool ()) round in
          let t = Calculate.begin_ ?collation ~matches:(fun raw -> Query.Matcher.matches m (Raw.decode raw)) compiled in
          incr asked;
          if Calculate.read t source then begin
            incr in_c;
            passed := !passed + Calculate.arrived t;
            check_eq "they counted" ~show:string_of_int ~equal:( = ) ~expected:(List.length matching) ~got:(Calculate.arrived t);
            let what = show selector ^ " " ^ show stage in
            same what ~expected:(Array (Query.Aggregate.run pipeline (List.to_seq matching))) ~got:(Array (List.of_seq (Calculate.groups t by outputs)))
          end;
          Calculate.close t;
          Array.iteri (fun form n -> given.(form) <- given.(form) + n) (close source)
        done
      done);
  let how_often = String.concat ", " (List.mapi (fun form name -> Printf.sprintf "%s %d" name given.(form)) (Array.to_list names)) in
  check (Printf.sprintf "C did %d of %d, for %d documents, from %s" !in_c !asked !passed how_often) (2 * !in_c > !asked && !passed > 50_000 && Array.for_all (fun n -> n > 2000) given)
