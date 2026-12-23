(* The engine and a collection in memory are given the same random writes and have to give the same answers: whatever the
   indexes, whatever the values. The one in memory has no index, so it looks at every document each time. *)
open Support

let pick l = List.nth l (Random.int (List.length l))

let scalar () : Bson.t =
  match Random.int 14 with
  | 0 -> Null
  | 1 | 2 | 3 | 4 -> Int (Random.int 6)
  | 5 -> Float (pick [ 2.5; nan; -1.; 3. ])
  | 6 -> Decimal128 (pick [ "2.5"; "4"; "1E+3" ])
  | 7 -> Int64 (pick [ 9007199254740993L; 2L ])
  | 8 | 9 | 10 -> String (pick [ "x"; "xy"; "y"; "z"; "" ])
  | 11 -> Bool (Random.bool ())
  | 12 -> Date (Int64.of_int (Random.int 3))
  | _ -> String (pick [ "x"; "y" ] ^ String.make 1500 'l' ^ pick [ "a"; "b" ])

let value () : Bson.t =
  match Random.int 10 with
  | 0 | 1 -> Array (List.init (Random.int 4) (fun _ -> scalar ()))
  | 2 -> Document [ ("k", scalar ()) ]
  | 3 -> Array (List.init (1 + Random.int 2) (fun _ -> d [ ("k", scalar ()); ("m", scalar ()) ]))
  | _ -> scalar ()

let fields = [ "a"; "b"; "c" ]
let uniq l = List.sort_uniq (fun (a, _) (b, _) -> compare a b) l

(* what an index of two fields inside one array is for *)
let nested () : Bson.t =
  let inside () = d (uniq (List.init (1 + Random.int 2) (fun _ -> (pick [ "k"; "m" ], scalar ())))) in
  match Random.int 4 with 0 -> inside () | 1 -> Array (List.init (Random.int 3) (fun _ -> Bson.Array [ inside () ])) | _ -> Array (List.init (Random.int 4) (fun _ -> inside ()))
let some_fields f = List.filter_map (fun name -> if Random.int 4 = 0 then None else Some (name, f ())) fields
let next = ref 0

let new_id () : Bson.t =
  incr next;
  match Random.int 8 with
  | 0 -> String (Printf.sprintf "%d%s" !next (String.make 600 'i'))
  | 1 -> Document [ ("n", Int !next) ]
  | 2 -> Float (float_of_int !next +. 0.5)
  | _ -> Int !next

let document () = d (("_id", new_id ()) :: some_fields (fun () -> if Random.int 4 = 0 then nested () else value ()))
let field () = pick [ "a"; "b"; "c"; "a"; "a.k"; "b.k"; "b.m"; "a.0" ]

let rec condition () : Bson.t =
  match Random.int 18 with
  | 0 | 1 | 2 | 3 -> value ()
  | 4 -> d [ ("$gt", scalar ()) ]
  | 5 -> d [ ("$gte", scalar ()); ("$lt", scalar ()) ]
  | 6 -> d [ ("$lte", scalar ()) ]
  | 7 | 8 -> d [ ("$in", l (List.init (Random.int 4) (fun _ -> value ()))) ]
  | 9 -> d [ ("$ne", scalar ()) ]
  | 10 -> d [ ("$exists", Bool (Random.bool ())) ]
  | 11 -> d [ ("$regex", s (pick [ "^x"; "y"; "^" ])) ]
  | 12 -> d [ ("$elemMatch", pick [ d [ ("$gte", scalar ()) ]; d [ ("$gt", scalar ()); ("$lt", scalar ()) ]; d [ ("k", scalar ()) ] ]) ]
  | 13 | 14 -> d [ ("$elemMatch", d (uniq (List.init (1 + Random.int 2) (fun _ -> (pick [ "k"; "m" ], if Random.int 4 = 0 then condition () else pick [ scalar (); d [ ("$gt", scalar ()) ] ]))))) ]
  | 15 -> d [ ("$type", pick [ s "number"; s "string"; s "array"; i 10; l [ i 2; i 8 ] ]) ]
  | 16 -> d [ ("$nin", l (List.init (Random.int 3) (fun _ -> scalar ()))) ]
  | _ -> d [ ("$not", d [ ("$gt", scalar ()) ]) ]

let rec selector depth : Bson.t =
  match if depth = 0 then 0 else Random.int 9 with
  | 7 -> d [ ("$or", l (List.init (1 + Random.int 3) (fun _ -> selector (depth - 1)))) ]
  | 8 -> d [ ("$and", l [ selector (depth - 1); selector (depth - 1) ]) ]
  | _ -> d (uniq (List.init (1 + Random.int 3) (fun _ -> (field (), condition ()))))

let change () =
  match Random.int 6 with
  | 0 | 1 | 2 -> set [ (pick fields, value ()) ]
  | 3 -> d [ ("$unset", d [ (pick fields, i 1) ]) ]
  | 4 -> d (some_fields value)
  | _ -> d [ ("$push", d [ (pick fields, scalar ()) ]) ]

(* with the id last, so that there is only one right order *)
let sort () =
  let names = List.sort_uniq compare (List.init (1 + Random.int 2) (fun _ -> pick [ "a"; "b"; "c"; "a.k"; "b.k"; "b.m" ])) in
  d (List.map (fun n -> (n, pick [ up; down ])) (if Random.bool () then names else List.rev names) @ [ ("_id", pick [ up; down ]) ])

(* The next page of a sorted list, as programs ask for it: what comes behind in the first field, or is the same there and comes
   behind in the second, and so on. Some write that as one [$or], and some as one inside the other. And there are lists that go on
   at two places. *)
let rec next_page sort : Bson.t =
  let behind dir v = d [ ((if dir = up then "$gt" else "$lt"), v) ] in
  let last = List.map (fun (name, dir) -> (name, dir, if name = "_id" then i (Random.int (!next + 1)) else scalar ())) (Bson.fields sort) in
  let rec flat same = function (name, dir, v) :: rest -> d (same @ [ (name, behind dir v) ]) :: flat (same @ [ (name, v) ]) rest | [] -> [] in
  let rec inside = function
    | (name, dir, v) :: rest when rest <> [] -> d [ ("$or", l [ d [ (name, behind dir v) ]; the_same name v rest ]) ]
    | last -> d (List.map (fun (name, dir, v) -> (name, behind dir v)) last)
  and the_same name v rest = d ((name, v) :: Bson.fields (inside rest)) in
  match (Random.int 3, last) with
  | 0, _ -> d [ ("$or", l (flat [] last)) ]
  | 1, (name, _, v) :: rest when rest <> [] -> d [ ("$or", l [ the_same name v rest; next_page sort ]) ]
  | _ -> inside last

let try_ f = match f () with v -> Ok v | exception Refused.Refused (n, _) -> Error n

let index_sets : (string * (Engine.t -> Engine.collection -> unit)) list =
  let set name l = (name, fun db c -> List.iter (fun f -> f db c) l) in
  let on ?sparse ?partial keys db c = index ?sparse ?partial db c keys in
  [ set "single" [ on [ ("a", up) ]; on [ ("b", down) ]; on [ ("c", up) ] ];
    set "compound" [ on [ ("a", up); ("b", down) ]; on [ ("b", up); ("c", up); ("a", down) ] ];
    set "long compound" [ on [ ("a", down); ("b.k", up); ("c", down); ("_id", up) ]; on [ ("c", up); ("b.m", down); ("b.k", up); ("a.k", up) ] ];
    set "nested" [ on [ ("a.k", up); ("a.m", up) ]; on [ ("b.k", down); ("b.m", up); ("c", up) ]; on [ ("b.m", up); ("a", up) ] ];
    set "sparse" [ on ~sparse:true [ ("a", up) ]; on ~sparse:true [ ("b", up); ("c", up) ] ];
    set "dotted" [ on [ ("a.k", up) ]; on [ ("b.k", up); ("b.m", down) ]; on [ ("a.0", up) ] ];
    set "partial"
      [ on ~partial:(d [ ("b", d [ ("$gte", i 2) ]) ]) [ ("a", up) ]; on ~partial:(d [ ("c", d [ ("$exists", Bool true) ]) ]) [ ("c", up); ("a", up) ] ] ]

let same_docs = List.equal Bson.same
let by_id = List.sort (fun a b -> Bson.compare (Option.get (Bson.get a "_id")) (Option.get (Bson.get b "_id")))

(* [together]: many writes in one transaction, where the entries of the indexes wait for each other until somebody reads *)
let run_one name indexes seed ~arrays ~together =
  with_db (fun db ->
      Random.init seed;
      next := 0;
      let c = Engine.collection db "t" and m = Minimongo.create () in
      indexes db c;
      let tx = ref (if together then Some (Engine.begin_txn db) else None) in
      let end_txn how = Option.iter (how db) !tx; tx := None in
      (* all of it is done or nothing, in a transaction as well *)
      let whole f = match !tx with Some tx -> Engine.part tx (fun tx -> f (Some tx)) | None -> f None in
      let one_of_them () = i (Random.int (!next + 1)) in
      let rec plain : Bson.t -> Bson.t = function
        | Array (x :: _) -> plain x
        | Array [] -> Null
        | Document f -> Document (List.map (fun (k, v) -> (k, plain v)) f)
        | v -> v
      in
      let fit v = if arrays then v else plain v in
      let compare_both what q ours theirs =
        match (ours, theirs) with
        | Ok a, Ok b when same_docs a b -> ()
        | Error a, Error b when a = b -> ()
        | _ ->
          let show = function Ok docs -> show_docs docs | Error n -> Printf.sprintf "refused %d" n in
          fail
            (Printf.sprintf "%s, seed %d: %s\n%s\nengine:\n%s\nmemory:\n%s\n" name seed what q (show ours) (show theirs))
      in
      Fun.protect ~finally:(fun () -> end_txn Engine.abort_txn) @@ fun () ->
      for n = 1 to 400 do
        if together && Random.int 100 = 0 then begin end_txn Engine.commit_txn; tx := Some (Engine.begin_txn db) end;
        (match Random.int 10 with
         | 0 | 1 | 2 | 3 | 4 ->
           let doc = fit (document ()) in
           let doc = if together && Random.bool () then d (("_id", one_of_them ()) :: List.tl (Bson.fields doc)) else doc in
           let a = try_ (fun () -> Engine.insert db ?tx:!tx c doc) and b = try_ (fun () -> Minimongo.insert m doc) in
           (* two arrays in one index are refused by the one that has it *)
           if a = Error 171 then Result.iter (fun _ -> ignore (Minimongo.remove m (d [ ("_id", Option.get (Bson.get doc "_id")) ]))) b
           else if Result.is_error a <> Result.is_error b then fail "one refuses the insert"
         | 5 | 6 -> (
           let q = selector 1 and u = fit (change ()) and multi = Random.bool () in
           let one = Minimongo.fetch (Minimongo.find m ~selector:q ~sort:(d [ ("_id", up) ]) ()) in
           let multi = multi && not (List.exists (fun (k, _) -> k.[0] <> '$') (Bson.fields u)) in
           (* which one is changed is up to the index, so it is named *)
           let q = if multi then q else match one with x :: _ -> d [ ("_id", Option.get (Bson.get x "_id")) ] | [] -> q in
           match try_ (fun () -> whole (fun tx -> Engine.update db ?tx c ~multi ~upsert:false q u)) with
           | Ok (a : Engine.updated) -> (
             match try_ (fun () -> Minimongo.update m ~multi q u) with
             | Ok n -> if a.matched <> n then fail (Printf.sprintf "seed %d: %s %s: %d and %d" seed (Bson.to_string q) (Bson.to_string u) a.matched n)
             | Error e -> fail (Printf.sprintf "memory alone refuses %s with %d" (Bson.to_string u) e))
           | Error 171 -> ()
           | Error n -> if try_ (fun () -> Minimongo.update m ~multi q u) <> Error n then fail (Printf.sprintf "seed %d: the engine alone refuses %s with %d" seed (Bson.to_string u) n))
         | 7 ->
           if together || Random.int 3 = 0 then begin
             let q = if together && Random.int 10 > 0 then d [ ("_id", one_of_them ()) ] else selector 1 in
             let a = Engine.remove db ?tx:!tx c q and b = Minimongo.remove m q in
             if a <> b then fail (Printf.sprintf "seed %d: %d and %d removed by %s" seed a b (Bson.to_string q))
           end
         | _ -> ());
        if n mod (if together then 40 else 4) = 0 then begin
          let q = selector 2 in
          let text = Bson.to_string q in
          compare_both "find" text (try_ (fun () -> by_id (Engine.find db ?tx:!tx c q))) (try_ (fun () -> by_id (Minimongo.fetch (Minimongo.find m ~selector:q ()))));
          let count = try_ (fun () -> [ d [ ("n", i (Engine.count db ?tx:!tx c q)) ] ]) in
          compare_both "count" text count (try_ (fun () -> [ d [ ("n", i (Minimongo.count (Minimongo.find m ~selector:q ()))) ] ]));
          let sort = sort () and skip = Random.int 4 and limit = Random.int 6 in
          let q =
            match Random.int 6 with
            | 0 | 1 -> all
            | 2 -> next_page sort
            | 3 -> d [ ("$and", l [ next_page sort; selector 1 ]) ]
            | _ -> q
          in
          compare_both "sorted"
            (Printf.sprintf "%s sort %s skip %d limit %d: %s" (Bson.to_string q) (Bson.to_string sort) skip limit (Bson.to_string (Engine.explain db ~sort ~limit c q)))
            (try_ (fun () -> Engine.find db ?tx:!tx c ~sort ~skip ~limit q))
            (try_ (fun () -> Minimongo.fetch (Minimongo.find m ~selector:q ~sort ~skip ~limit ())))
        end
      done;
      end_txn Engine.commit_txn;
      List.iter (fun (i : Check.index) -> if i.wrong <> [] then fail (Printf.sprintf "%s, seed %d: %s: %s" name seed i.spec.name (String.concat ", " i.wrong))) (Engine.check db c).indexes;
      Eio.Switch.run (fun sw ->
          using ~sw (fun copy ->
              Engine.oplog_apply copy (Engine.oplog_tail db ~from_lsn:0L ~limit:max_int);
              let contents db = Ok (by_id (Engine.find db (Engine.collection db "t") all)) in
              compare_both "the log, done again elsewhere," "" (contents copy) (contents db))))

(* more of them with BURROW_ROUNDS=1000 *)
let rounds = Option.value ~default:12 (Option.bind (Sys.getenv_opt "BURROW_ROUNDS") int_of_string_opt)

let () =
  List.iter
    (fun (name, indexes) ->
      test_unit (name ^ " indexes") (fun () ->
          for seed = 1 to rounds do List.iter (fun together -> run_one name indexes seed ~arrays:(seed mod 2 = 0) ~together) [ false; true ] done))
    index_sets

let () = exit (run ())
