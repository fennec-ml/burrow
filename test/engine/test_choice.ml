(* A large collection whose values are not spread evenly, with many indexes. Whichever way a query takes there, it finds the same, and what it reads
   is not much more than through the index that would have been the best one. *)
open Support

let pick l = List.nth l (Random.int (List.length l))
let cities = [ "Bonn"; "Hof"; "Jena"; "Kiel"; "Köln"; "Ulm" ]
let states = [ "open"; "open"; "open"; "open"; "open"; "open"; "paid"; "paid"; "paid"; "sent"; "sent"; "void" ]
let n = 14_000

(* A few users have most of the orders. A city belongs to the user, and those that are open are the latest ones. *)
let order k =
  let user = let r = Random.float 1. in int_of_float (r *. r *. r *. 700.) in
  let state = if k > n * 9 / 10 then pick states else pick (drop 6 states) in
  d [ ("_id", i k); ("user", i user); ("city", s (List.nth cities (user mod 6))); ("state", s state); ("at", i ((k * 10) + Random.int 300)); ("total", i (Random.int 500));
      ("tags", l (List.init (Random.int 3) (fun _ -> i (Random.int 20)))) ]

let indexes =
  [ [ ("user", up); ("at", down) ]; [ ("state", up); ("at", down); ("total", up) ]; [ ("city", up); ("state", up); ("total", up) ]; [ ("at", up) ]; [ ("total", up) ];
    [ ("tags", up); ("at", down) ]; [ ("user", up); ("state", up); ("city", up); ("at", up) ] ]

let rec query () =
  let range top =
    let from = Random.int top in
    d (pick [ [ ("$gt", i from) ]; [ ("$lt", i from) ]; [ ("$gte", i from); ("$lt", i (from + (top / 100))) ]; [ ("$gte", i from); ("$lt", i (from + (top / 5))) ] ])
  and among f = d [ ("$in", l (List.init (2 + Random.int 3) (fun _ -> f ()))) ] in
  let user () = i (Random.int 60 * Random.int 12) and state () = s (pick [ "open"; "paid"; "sent"; "void" ]) and city () = s (pick cities) in
  let condition = function
    | "user" -> pick [ user (); user (); range 700; among user ]
    | "state" -> pick [ state (); state (); d [ ("$ne", state ()) ]; among state ]
    | "city" -> pick [ city (); city (); among city ]
    | "at" -> range (n * 10)
    | "_id" -> pick [ i (Random.int n); range n; range n; among (fun () -> i (Random.int n)) ]
    | "total" -> pick [ i (Random.int 500); range 500 ]
    | _ -> i (Random.int 20)
  in
  let fields = List.sort_uniq compare (List.init (1 + Random.int 3) (fun _ -> pick [ "user"; "state"; "city"; "at"; "total"; "tags"; "_id" ])) in
  let either () = d [ ("$or", l (List.init (2 + Random.int 2) (fun _ -> let q, _, _ = query () in q))) ] in
  let sort =
    pick [ None; Some (d [ (pick [ "at"; "total"; "user" ], pick [ up; down ]); ("_id", up) ]); Some (d [ ("at", pick [ up; down ]) ]); Some (d [ ("_id", pick [ up; down ]) ]) ]
  in
  ((if Random.int 4 = 0 then either () else d (List.map (fun field -> (field, condition field)) fields)), sort, pick [ None; Some 10; Some 100 ])

(* What it takes, in documents that are looked up. Those that are read as they lie are a quarter of the work, and an entry is a fifth. To sort one is half of it, but
   if only the first ones are wanted, most of the others are only compared with the last of these. *)
let work ?(limit = max_int) effort =
  let sorted n =
    let all = float_of_int n and first = float_of_int limit in
    (0.15 *. all) +. (0.35 *. if limit < n then first *. (1. +. log (all /. first)) else all)
  in
  let of_look (look : Effort.look) =
    let lying = List.exists (fun (scan : _ Query.Plan.scan) -> scan.source = Records) look.plan.scans in
    (float_of_int look.documents *. if lying then 0.25 else 1.) +. (float_of_int (Effort.keys_of look) /. 5.) +. if look.plan.sorted then 0. else sorted look.matched
  in
  List.fold_left (fun n look -> n +. of_look look) 0. (Effort.looks effort)

(* Whether these are the documents that match, in this order, or the first of them. For several answers to one question the documents are looked through once. *)
let is_right docs (q, sort, limit) =
  let matches = Query.Matcher.matches (Query.Matcher.compile q) and order = Query.Sorter.compile (Option.value sort ~default:all) in
  let expected = Query.Sorter.sort_by ?limit order Fun.id (List.to_seq (List.filter matches docs)) in
  let keys docs = List.map (fun x -> List.map fst (Query.Sorter.keys order x)) docs in
  let in_order = keys expected in
  fun found ->
    List.compare_lengths found expected = 0
    && List.for_all matches found
    && List.length (List.sort_uniq compare (ids found)) = List.length found
    && (sort = None || List.equal (List.equal Bson.equal) in_order (keys found))

let shown (q, sort, limit) =
  let beside what show = Option.fold ~none:"" ~some:(fun x -> what ^ show x) in
  Bson.to_string q ^ beside " sort " Bson.to_string sort ^ beside " limit " string_of_int limit

let with_orders ?(n = n) f =
  with_db (fun db ->
      let c = Engine.collection db "orders" and docs = List.init n order in
      ignore (Engine.insert_many db c docs);
      List.iter (index db c) indexes;
      f db c docs)

let%test_unit "the way that is chosen, and the best one" =
  let in_all = ref 0. and best_in_all = ref 0. in
  let ask db c docs =
    let ((q, sort, limit) as asked) = query () in
    let is_right = is_right docs asked in
    let through hint =
      let effort = Effort.make () in
      let found = Engine.find db ~effort ?hint ?sort ?limit c q in
      check (Printf.sprintf "%s by %s" (shown asked) (Option.value hint ~default:"what is chosen")) (is_right found);
      (List.length found, work ?limit effort)
    in
    let given, ours = through None in
    let best = List.fold_left (fun best keys -> Float.min best (snd (through (Some (name_of keys))))) (snd (through (Some "_id_"))) indexes in
    in_all := !in_all +. ours;
    best_in_all := !best_in_all +. best;
    (* to begin takes as long as some documents, and to make OCaml's values of one as long as to look it up *)
    let always = 60. +. float_of_int given in
    let far = (ours +. always) /. (best +. always) in
    check (Printf.sprintf "%.1f times as much as the best way: %s" far (shown asked)) (far < 3.)
  in
  List.iter (fun seed -> Random.init seed; with_orders (fun db c docs -> for _ = 1 to 45 do ask db c docs done)) [ 17; 18; 19 ];
  check (Printf.sprintf "%.0f in all, and the best ways %.0f" !in_all !best_in_all) (!in_all < 1.05 *. !best_in_all)

(* the pages that it has written are in memory of its own *)
let%test_unit "in a transaction that has written" =
  Random.init 12;
  with_orders (fun db c docs ->
      let change x =
        if Random.int 3 > 0 then x
        else d (List.map (function "total", _ -> ("total", i (Random.int 500)) | "state", _ -> ("state", s (pick states)) | field -> field) (Bson.fields x))
      in
      let changed = List.map (fun x -> (x, change x)) docs in
      let find ?tx (q, sort, limit) = Engine.find db ?tx ?sort ?limit c q in
      let tx = Engine.begin_txn db in
      Fun.protect ~finally:(fun () -> Engine.abort_txn db tx) @@ fun () ->
      let update (before, after) = if before != after then ignore (Engine.update db ~tx c ~multi:false ~upsert:false (d [ ("_id", Option.get (Bson.get before "_id")) ]) after) in
      List.iter update changed;
      let now = List.map snd changed in
      for _ = 1 to 60 do
        let asked = query () in
        check (shown asked) (is_right now asked (find ~tx asked));
        check ("before: " ^ shown asked) (is_right docs asked (find asked))
      done)

(* Nobody asks for the first field of the index, but it has few values, and behind each of them the rest is in order. *)
let%test_unit "an index is good for its second field too" =
  with_db (fun db ->
      let c = Engine.collection db "orders" in
      ignore (Engine.insert_many db c (List.init n (fun k -> d [ ("_id", i k); ("shop", i (k mod 4)); ("number", i (k / 4)) ])));
      index db c [ ("shop", up); ("number", up) ];
      let looked_at q =
        let effort = Effort.make () in
        let found = Engine.find db ~effort c q in
        (List.length found, work effort)
      in
      let found, one = looked_at (d [ ("number", i 777) ]) in
      check (Printf.sprintf "%d found, for the work of %.0f documents" found one) (found = 4 && one < 50.);
      let found, some = looked_at (d [ ("number", d [ ("$gte", i 100); ("$lt", i 110) ]) ]) in
      check (Printf.sprintf "%d found, for the work of %.0f documents" found some) (found = 40 && some < 150.))

(* What an index has of one value is in the order of the _id, and so is the collection itself. *)
let%test_unit "each branch of an $or by a way of its own, in one order" =
  Random.init 5;
  with_orders ~n:3000 (fun db c docs ->
      let branches =
        [ ("_id", i 1700); ("_id", d [ ("$in", l [ i 5; i 2900; i 1701 ]) ]); ("_id", d [ ("$gte", i 2800) ]); ("_id", d [ ("$gt", i 40); ("$lt", i 90) ]);
          ("user", i 7); ("total", i 250); ("total", d [ ("$in", l [ i 3; i 4 ]) ]); ("tags", i 3); ("at", d [ ("$lt", i 2000) ]) ]
      and sorts = [ None; Some (d [ ("_id", up) ]); Some (d [ ("_id", down) ]); Some (d [ ("at", down); ("_id", down) ]) ] in
      let merged = ref 0 in
      let ask a b sort =
        let q = d [ ("$or", l [ d [ a ]; d [ b ] ]) ] in
        List.iter (fun limit -> let asked = (q, sort, limit) in check (shown asked) (is_right docs asked (Engine.find db ?sort ?limit c q))) [ None; Some 7 ];
        match Engine.plan db ?sort ~limit:7 c q with
        | Some { merged = true; scans; _ } ->
          let lying, by_index = List.partition (fun (scan : _ Query.Plan.scan) -> scan.source = Records) scans in
          if lying <> [] && by_index <> [] then incr merged
        | _ -> ()
      in
      List.iter (fun a -> List.iter (fun b -> List.iter (ask a b) sorts) branches) branches;
      check (Printf.sprintf "%d of them with both kinds of ways" !merged) (!merged >= 20))
