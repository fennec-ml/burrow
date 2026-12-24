(* A collection in memory with indexes answers as one without: the same documents in the same order, also those that sort alike. *)
open Burrow_core
module C = Minimongo

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let l = Bson.array
let up = i 1
let down = i (-1)
let check_eq = Hunt_unit.check_eq

(* ---- at random ----------------------------------------------------------------------------------- *)

let pick l = List.nth l (Random.int (List.length l))
let some most f = List.init (Random.int (most + 1)) (fun _ -> f ())
let fields_of f l = d (List.sort_uniq (fun (a, _) (b, _) -> compare a b) (List.map (fun n -> (n, f ())) l))

let scalar () : Bson.t =
  match Random.int 12 with
  | 0 -> Null
  | 1 -> pick [ Bson.Float 2.5; Float nan; Float 3.; Decimal128 "2"; Int64 4L; Float (-0.) ]
  | 2 | 3 -> s (pick [ ""; "x"; "xy"; "y" ])
  | 4 -> pick [ Bson.Bool true; Date 0L; Regex { pattern = "x"; options = "" } ]
  | _ -> i (Random.int 4)

let rec value depth : Bson.t =
  match if depth = 0 then 9 else Random.int 9 with
  | 0 | 1 -> l (some 3 (fun () -> value (depth - 1)))
  | 2 | 3 -> fields_of (fun () -> value (depth - 1)) (some 2 (fun () -> pick [ "k"; "m"; "0"; "k.m" ]))
  | _ -> scalar ()

let names = [ "a"; "b"; "c" ]
let paths = [ "a"; "b"; "c"; "a.k"; "a.m"; "b.k"; "a.0"; "a.0.k"; "b.k.m"; "n"; "_id" ]

(* and one field that is never an array *)
let document id =
  let n = if Random.int 4 > 0 then [ ("n", scalar ()) ] else [] in
  d ((("_id", id) :: Bson.fields (fields_of (fun () -> value 2) (List.filter (fun _ -> Random.int 4 > 0) names))) @ n)

let rec condition () : Bson.t =
  match Random.int 15 with
  | 14 ->
    pick
      [ d []; l []; d [ ("$exists", Bool true); ("$ne", scalar ()) ]; d [ ("$ne", Null) ]; d [ ("$type", l [ s "object"; i 16 ]) ]; d [ ("$gt", Min_key) ] ]
  | 0 -> d [ (pick [ "$gt"; "$gte"; "$lt"; "$lte"; "$ne" ], scalar ()) ]
  | 1 -> d [ ("$gte", scalar ()); ("$lt", scalar ()) ]
  | 2 | 3 | 4 -> d [ (pick [ "$in"; "$in"; "$nin" ], l (some 4 (fun () -> value 1))) ]
  | 5 -> d [ ("$exists", Bool (Random.bool ())) ]
  | 6 ->
    let of_element = [ d [ ("$gte", scalar ()) ]; fields_of condition [ pick [ "k"; "m" ] ]; d [ ("$elemMatch", d [ ("$gte", scalar ()) ]) ] ] in
    d [ ("$elemMatch", pick of_element) ]
  | 7 -> d [ ("$type", pick [ s "number"; s "array"; i 10 ]) ]
  | 8 -> d [ ("$regex", s (pick [ "^x"; "y" ])) ]
  | _ -> scalar ()

let rec selector depth =
  match if depth = 0 then 0 else Random.int 8 with
  | 6 -> d [ ("$or", l (List.init (1 + Random.int 3) (fun _ -> selector (depth - 1)))) ]
  (* through one index *)
  | 5 -> let field = pick paths in d [ ("$or", l (List.init (2 + Random.int 2) (fun _ -> fields_of condition (field :: some 1 (fun () -> pick paths))))) ]
  | 7 -> d [ ("$and", l [ selector (depth - 1); selector (depth - 1) ]) ]
  | _ -> fields_of condition (List.init (1 + Random.int 2) (fun _ -> pick paths))

let order () = d (List.sort_uniq (fun (a, _) (b, _) -> compare a b) (some 2 (fun () -> (pick paths, pick [ up; down ]))))

let query () =
  let number most = if Random.int 3 = 0 then Random.int most else 0 in
  Backend.query ~selector:(selector 2) ~sort:(order ()) ~skip:(number 6) ~limit:(number 9) ()

let index ?(unique = false) ?(sparse = false) ?partial ?options keys c =
  C.ensure_index c ~name:(Bson.to_string (d keys)) ~keys:(d keys) ~unique ~sparse ?partial ?options

let sets =
  [ [ index [ ("a", up) ]; index [ ("b", down) ]; index [ ("c", up) ] ]; [ index [ ("a", up); ("b", down) ]; index [ ("c", up); ("a", up); ("b", up) ] ];
    [ index [ ("a.k", up); ("a.m", down) ]; index [ ("b.k", up); ("c", up) ] ]; [ index [ ("a.0", up) ]; index [ ("b.k.m", up); ("_id", down) ] ];
    [ index ~sparse:true [ ("a", up) ]; index ~sparse:true [ ("b", up); ("c", down) ] ]; [ index ~sparse:true [ ("a.k", up) ]; index ~sparse:true [ ("b.k", down) ] ];
    [ index ~partial:(d [ ("b", d [ ("$gte", i 2) ]) ]) [ ("a", up) ]; index ~partial:(d [ ("c", d [ ("$exists", Bool true) ]) ]) [ ("c", up); ("a.k", up) ] ] ]

(* the same for an index of every path, or of some *)
let only fields = [ ("wildcardProjection", d fields) ]

let wildcards =
  [ [ index [ ("$**", up) ] ]; [ index [ ("$**", down) ]; index [ ("a", up) ] ]; [ index [ ("a.$**", up) ]; index [ ("b.k.$**", down) ] ];
    [ index [ ("$**", up) ] ~options:(only [ ("a.k", i 0); ("c", i 0) ]) ];
    [ index [ ("$**", up) ] ~options:(only [ ("a.k", i 1); ("b", i 1); ("_id", i 1) ]) ];
    [ index [ ("n", up); ("a.$**", up) ]; index [ ("b.$**", down); ("n", down) ] ]; [ index [ ("n", down); ("$**", up) ] ~options:(only [ ("n", i 0) ]) ];
    [ index [ ("a.0.$**", up) ]; index [ ("$**", up) ] ~partial:(d [ ("b", d [ ("$exists", Bool true) ]) ]) ] ]

let attempt f = match f () with x -> Ok x | exception Query.Refused.Refused _ -> Error ()

let write c =
  let one = d [ ("_id", i (Random.int 60)) ] in
  ignore
    (attempt (fun () ->
         match Random.int 5 with
         | 0 -> ignore (C.remove c one)
         | 1 -> C.put c (document (i (Random.int 60)))
         | 2 -> ignore (C.insert c (document (i (100 + Random.int 1000))))
         | _ -> ignore (C.update c ~multi:true (if Random.int 3 = 0 then selector 1 else one) (d [ ("$set", d [ (pick names, value 2) ]) ]))))

let answer c q = attempt (fun () -> let found = C.of_query c q in (C.fetch found, C.count found, C.is_empty found, C.first found))

(* asks both *)
let same_answer indexed bare q =
  let got = answer indexed q and expected = answer bare q in
  if compare got expected <> 0 then
    let show = function Ok (docs, n, _, _) -> Printf.sprintf "%d: %s" n (Bson.to_string (l docs)) | Error () -> "refused" in
    Hunt_unit.fail
      (Printf.sprintf "%s, sort %s, skip %d, limit %d, by %s\n%s\nbut without an index\n%s" (Bson.to_string q.Backend.selector) (Bson.to_string q.sort) q.skip q.limit
         (Bson.to_string (C.explain (C.of_query indexed q))) (show got) (show expected))

let filled docs = let c = C.create () in List.iter (fun x -> ignore (C.insert c x)) docs; c

(* others with BURROW_SEED=7 *)
let seed = Option.value ~default:3 (Option.bind (Sys.getenv_opt "BURROW_SEED") int_of_string_opt)

let%test_unit "no index changes an answer, nor its order" =
  Random.init seed;
  List.iter
    (fun (documents, rounds, questions) ->
      List.iter
        (fun indexes ->
          for _ = 1 to rounds do
            let c = filled (List.init documents (fun n -> document (i n))) in
            List.iter (fun index -> ignore (attempt (fun () -> index c))) indexes;
            for _ = 1 to 10 do write c done;
            let bare = filled C.(fetch (find c ())) in
            for _ = 1 to questions do same_answer c bare (query ()) done
          done)
        (sets @ wildcards))
    [ (8, 20, 60); (60, 10, 100); (1500, 1, 60) ]

let%test_unit "and where random questions seldom get to" =
  let ask docs index ?(sort = []) selector =
    let docs = List.mapi (fun n fields -> d (("_id", i n) :: fields)) docs in
    let indexed = filled docs in
    index indexed;
    same_answer indexed (filled docs) (Backend.query ~selector:(d selector) ~sort:(d sort) ())
  in
  let at_least n = d [ ("$gte", i n) ] in
  (* those that sort alike are not next to each other in the index, for others are among them *)
  ask [ [ ("a", i 5); ("b", i 2) ]; [ ("a", i 3); ("b", i 1) ]; [ ("a", i 1); ("b", i 2) ] ] (index [ ("a", up); ("b", up) ]) [ ("a", at_least 0); ("b", i 2) ] ~sort:[ ("b", up) ];
  (* a document is there with other values than the one that is asked for *)
  ask [ [ ("a", i 1); ("b", i 2) ]; [ ("a", i 1); ("b", l [ i 1; i 2 ]) ] ] (index [ ("a", up); ("b", up) ]) [ ("a", at_least 0); ("b", i 2) ] ~sort:[ ("a", up) ];
  (* a sparse index does not know that an element has no such field, and a sort goes by that *)
  ask [ [ ("a", l [ d [ ("k", i 0) ] ]) ]; [ ("a", l [ d [ ("k", i 1) ]; d [] ]) ] ] (index ~sparse:true [ ("a.k", up) ]) [ ("a.k", at_least 0) ] ~sort:[ ("a.k", up) ];
  (* of an array in the array the index has the whole *)
  ask [ [ ("a", l [ l [ i 1; i 2 ] ]) ]; [ ("a", l [ i 1 ]) ] ] (index [ ("a", up) ]) [ ("a", d [ ("$elemMatch", d [ ("$elemMatch", d [ ("$gte", i 1) ]) ]) ]) ];
  (* 1 is no int alone *)
  ask [ [ ("a", i 1) ]; [ ("a", Float 1.) ] ] (index ~partial:(d [ ("a", d [ ("$type", s "int") ]) ]) [ ("b", up) ]) [ ("a", i 1) ]

(* ---- which one is used ----------------------------------------------------------------------------- *)

let posts =
  let c = C.create () in
  index [ ("status", up); ("created", down) ] c;
  index [ ("tags", up) ] c;
  index ~sparse:true [ ("pinned", up) ] c;
  for n = 0 to 1999 do
    let pinned = if n mod 100 = 0 then [ ("pinned", i n) ] else [] in
    ignore (C.insert c (d ([ ("_id", i n); ("status", i (n mod 4)); ("created", i (n * 7 mod 2000)); ("tags", l [ i (n mod 50); i (n mod 7) ]) ] @ pinned)))
  done;
  c

let%test_unit "an index is used where it helps" =
  let rec shown e = match Bson.(get_string e "indexName", get_string e "stage", get_list e "inputStages") with
    | _, Some stage, Some inputs -> stage ^ " of " ^ String.concat ", " (List.sort_uniq compare (List.map shown inputs))
    | Some name, _, _ -> name ^ (if Bson.get_string e "direction" = Some "backward" then " backward" else "")
    | None, stage, _ -> Option.get stage
  in
  let by ?(sort = []) ?(limit = 0) selector expected =
    let c = C.find posts ~selector:(d selector) ~sort:(d sort) ~limit () in
    check_eq (Bson.to_string (d selector)) ~show:Fun.id ~expected ~got:(shown (C.explain c))
  in
  let feed = "{status: 1, created: -1}" in
  by [ ("status", i 1) ] feed;
  by [ ("status", i 1) ] ~sort:[ ("created", down) ] ~limit:20 feed;
  by [ ("status", i 1) ] ~sort:[ ("created", up) ] ~limit:20 (feed ^ " backward");
  by [ ("status", d [ ("$in", l [ i 1; i 2 ]) ]) ] ~sort:[ ("created", down) ] ~limit:20 feed;
  by [ ("status", i 1); ("created", d [ ("$lt", i 100) ]) ] feed;
  by [ ("status", d [ ("$gt", i 9) ]) ] feed;
  by [ ("tags", i 30) ] "{tags: 1}";
  by [ ("$or", l [ d [ ("tags", i 30) ]; d [ ("status", i 3); ("created", i 5) ] ]) ] ("OR of {status: 1, created: -1}, {tags: 1}");
  by [ ("$or", l [ d [ ("status", i 1) ]; d [ ("status", i 3); ("created", i 5) ] ]) ] feed;
  by
    [ ("$or", l [ d [ ("created", d [ ("$lt", i 5) ]) ]; d [ ("created", i 5); ("_id", d [ ("$lt", i 5) ]) ] ]); ("status", i 1) ]
    ~sort:[ ("created", down) ] ~limit:20 feed;
  by [ ("pinned", d [ ("$gt", i 5) ]) ] "{pinned: 1}";
  by [ ("_id", i 5); ("status", i 1) ] "IDHACK";
  (* not everything is in it *)
  by [] ~sort:[ ("pinned", up) ] "COLLSCAN";
  by [ ("pinned", Null) ] "COLLSCAN";
  (* the second field of an index says nothing without the first *)
  by [ ("created", i 5) ] "COLLSCAN";
  by [ ("status", d [ ("$gte", i 0) ]) ] "COLLSCAN"
