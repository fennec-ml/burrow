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
  match Random.int 11 with
  | 0 | 1 -> Array (List.init (Random.int 4) (fun _ -> scalar ()))
  | 10 ->
    let inner () = if Random.bool () then scalar () else Bson.Array (List.init (Random.int 3) (fun _ -> scalar ())) in
    if Random.int 4 = 0 then Document [] else Array (List.init (1 + Random.int 2) (fun _ -> inner ()))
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

(* where one of them has lost its end nothing is known of any from the entries of an index *)
let long_ids = ref true

let new_id () : Bson.t =
  incr next;
  match Random.int 8 with
  | 0 -> String (Printf.sprintf "%d%s" !next (String.make (pick [ (if !long_ids then 600 else 6); 50 + Random.int 20 ]) 'i'))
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
  | 12 ->
    let of_element () = pick [ d [ ("$gte", scalar ()) ]; d [ ("$gt", scalar ()); ("$lt", scalar ()) ]; d [ ("k", scalar ()) ]; d [ ("$in", l [ scalar (); value () ]) ] ] in
    d [ ("$elemMatch", if Random.int 3 = 0 then d [ ("$elemMatch", of_element ()) ] else of_element ()) ]
  | 13 | 14 -> d [ ("$elemMatch", d (uniq (List.init (1 + Random.int 2) (fun _ -> (pick [ "k"; "m" ], if Random.int 4 = 0 then condition () else pick [ scalar (); d [ ("$gt", scalar ()) ] ]))))) ]
  | 15 -> d [ ("$type", pick [ s "number"; s "string"; s "array"; i 10; l [ i 2; i 8 ] ]) ]
  | 16 -> d [ ("$nin", l (List.init (Random.int 3) (fun _ -> scalar ()))) ]
  | _ -> d [ ("$not", d [ ("$gt", scalar ()) ]) ]

(* what an expression compares with a constant, on either side of it, or with something else of the document *)
let rec expression depth : Bson.t =
  let path = s ("$" ^ field ()) and constant v = d [ ("$literal", v) ] in
  match Random.int (if depth = 0 then 9 else 12) with
  | 0 -> d [ ("$in", l [ path; constant (l (List.init (Random.int 4) (fun _ -> value ()))) ]) ]
  | 1 -> d [ ("$not", l [ expression 0 ]) ]
  | 2 ->
    let other = pick [ path; d [ ("$ifNull", l [ path; s ("$" ^ field ()) ]) ]; d [ ("$cond", l [ path; constant (scalar ()); s ("$" ^ field ()) ]) ] ] in
    d [ (pick [ "$eq"; "$ne"; "$lt"; "$gte" ], l [ s ("$" ^ field ()); other ]) ]
  | 9 -> d [ ("$or", l (List.init (1 + Random.int 3) (fun _ -> expression (depth - 1)))) ]
  | 10 | 11 -> d [ ("$and", l (List.init (1 + Random.int 3) (fun _ -> expression (depth - 1)))) ]
  | _ ->
    let operator = pick [ "$eq"; "$eq"; "$ne"; "$lt"; "$lte"; "$gt"; "$gte" ] and other = constant (if Random.int 4 = 0 then value () else scalar ()) in
    d [ (operator, l (if Random.bool () then [ path; other ] else [ other; path ])) ]

(* The collection itself is an index as well: of the ids. *)
let some_ids () : Bson.t =
  let one () =
    let n = Random.int (!next + 1) in
    pick [ Bson.Int n; Int n; Int n; Float (float_of_int n +. 0.5); Decimal128 (string_of_int n); String (string_of_int n); Document [ ("n", Int n) ] ]
  in
  match Random.int 7 with
  | 5 -> d [ ("$ne", one ()) ]
  | 6 -> d [ ("$nin", l (List.init (Random.int 4) (fun _ -> one ()))) ]
  | 0 -> one ()
  | 1 -> d [ ("$in", l (List.init (Random.int 5) (fun _ -> one ()))) ]
  | 2 -> d [ ("$gt", one ()) ]
  | 3 -> d [ ("$lte", one ()) ]
  | _ -> d [ ("$gte", one ()); ("$lt", one ()) ]

let rec selector depth : Bson.t =
  match if depth = 0 then Random.int 8 else Random.int 10 with
  | 0 -> d [ ("$expr", expression 1) ]
  | 1 -> d [ (field (), condition ()); ("$expr", expression 1) ]
  | 2 -> d (("_id", some_ids ()) :: if Random.bool () then [] else [ (field (), condition ()) ])
  | 8 -> d [ ("$or", l (List.init (1 + Random.int 3) (fun _ -> selector (depth - 1)))) ]
  | 9 -> d [ ("$and", l [ selector (depth - 1); selector (depth - 1) ]) ]
  | _ -> d (uniq (List.init (1 + Random.int 3) (fun _ -> (field (), condition ()))))

let change () =
  match Random.int 7 with
  (* the same values in another order *)
  | 6 -> l [ d [ ("$replaceWith", d (List.map (fun name -> (name, s ("$" ^ name))) (List.sort (fun _ _ -> Random.int 3 - 1) ("_id" :: fields)))) ] ]
  | 0 | 1 | 2 -> set [ (pick fields, value ()) ]
  | 3 -> d [ ("$unset", d [ (pick fields, i 1) ]) ]
  | 4 -> d (some_fields value)
  | _ -> d [ ("$push", d [ (pick fields, scalar ()) ]) ]

(* with the id last, so that there is only one right order *)
let sort () =
  let names = List.sort_uniq compare (List.init (Random.int 6 / 2) (fun _ -> pick [ "a"; "b"; "c"; "a.k"; "b.k"; "b.m" ])) in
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
    set "sparse" [ on ~sparse:true [ ("a", up) ]; on ~sparse:true [ ("b", up); ("c", up) ]; on ~sparse:true [ ("b.k", up) ] ];
    set "dotted" [ on [ ("a.k", up) ]; on [ ("b.k", up); ("b.m", down) ]; on [ ("a.0", up) ] ];
    set "partial"
      [ on ~partial:(d [ ("b", d [ ("$gte", i 2) ]) ]) [ ("a", up) ]; on ~partial:(d [ ("c", d [ ("$exists", Bool true) ]) ]) [ ("c", up); ("a", up) ] ];
    set "every path" [ on [ ("$**", up) ] ];
    set "some paths" [ on [ ("a.$**", down) ]; on [ ("b.k.$**", up) ]; on ~partial:(d [ ("b", d [ ("$gte", i 2) ]) ]) [ ("$**", down) ] ];
    set "fields and paths" [ on [ ("c", up); ("a.$**", up) ]; on [ ("b.$**", down); ("c", down) ] ] ]

(* two arrays in one index, or one beside [$**] *)
let is_of_index = function Error (171 | 7246301) -> true | _ -> false

let same_docs = List.equal Bson.same
let by_id = List.sort (fun a b -> Bson.compare (Option.get (Bson.get a "_id")) (Option.get (Bson.get b "_id")))

let rec without_arrays : Bson.t -> Bson.t = function
  | Array (x :: _) -> without_arrays x
  | Array [] -> Null
  | Document f -> Document (List.map (fun (k, v) -> (k, without_arrays v)) f)
  | v -> v

let rec without_decimals : Bson.t -> Bson.t = function
  | Decimal128 _ -> Float 2.5
  | Array l -> Array (List.map without_decimals l)
  | Document f -> Document (List.map (fun (k, v) -> (k, without_decimals v)) f)
  | v -> v

let rec without_long_ones : Bson.t -> Bson.t = function
  | String s when String.length s > 100 -> String (String.sub s 0 3)
  | Array l -> Array (List.map without_long_ones l)
  | Document f -> Document (List.map (fun (k, v) -> (k, without_long_ones v)) f)
  | v -> v

(* [together]: many writes in one transaction, where the entries of the indexes wait for each other until somebody reads.
   An index with keys that are too [long] is in no order, so there have to be collections without any. *)
let run_one name indexes seed ~arrays ~long ~together =
  with_db ~log:logged (fun db ->
      Random.init seed;
      next := 0;
      long_ids := long;
      let c = Engine.collection db "t" and m = Minimongo.create () in
      indexes db c;
      let tx = ref (if together then Some (Engine.begin_txn db) else None) in
      let end_txn how = Option.iter how !tx; tx := None in
      (* all of it is done or nothing, in a transaction as well *)
      let whole f = match !tx with Some tx -> Engine.part tx (fun tx -> f (Some tx)) | None -> f None in
      let one_of_them () = i (Random.int (!next + 1)) in
      let fit v = let v = if arrays then v else without_arrays v in if long then v else without_long_ones v in
      let compare_both what q ours theirs =
        match (ours, theirs) with
        | Ok a, Ok b when same_docs a b -> ()
        | Error a, Error b when a = b -> ()
        | _ ->
          let show = function Ok docs -> show_docs docs | Error n -> Printf.sprintf "refused %d" n in
          fail
            (Printf.sprintf "%s, seed %d: %s\n%s\nengine:\n%s\nmemory:\n%s\n" name seed what q (show ours) (show theirs))
      in
      Fun.protect ~finally:(fun () -> end_txn (Engine.abort_txn db)) @@ fun () ->
      for n = 1 to 400 do
        if together && Random.int 100 = 0 then begin end_txn (Engine.commit_txn db); tx := Some (Engine.begin_txn db) end;
        (match Random.int 10 with
         | 0 | 1 | 2 | 3 | 4 ->
           let doc = fit (document ()) in
           let doc = if together && Random.bool () then d (("_id", one_of_them ()) :: List.tl (Bson.fields doc)) else doc in
           let a = try_ (fun () -> Engine.insert db ?tx:!tx c doc) and b = try_ (fun () -> Minimongo.insert m doc) in
           (* which is refused by the one that has the index *)
           if is_of_index a then Result.iter (fun _ -> ignore (Minimongo.remove m (d [ ("_id", Option.get (Bson.get doc "_id")) ]))) b
           else if Result.is_error a <> Result.is_error b then fail "one refuses the insert"
         | 5 | 6 -> (
           let q = selector 1 and u = fit (change ()) and multi = Random.bool () in
           let one = Minimongo.fetch (Minimongo.find m ~selector:q ~sort:(d [ ("_id", up) ]) ()) in
           let multi = multi && not (List.exists (fun (k, _) -> k.[0] <> '$') (Bson.fields u)) in
           (* which one is changed is up to the index, so it is named *)
           let id = match one with x :: _ -> Bson.get x "_id" | [] -> None in
           let q = match id with Some id when not multi -> d [ ("_id", id) ] | _ -> q in
           (* a number stays the same one with another type *)
           let u = match (u, id) with Document ((name, _) :: _ as fields), Some (Int n) when name.[0] <> '$' && Random.bool () -> d (("_id", Bson.Float (float n)) :: fields) | _ -> u in
           match try_ (fun () -> whole (fun tx -> Engine.update db ?tx c ~multi ~upsert:false q u)) with
           | Ok (a : Engine.updated) -> (
             match try_ (fun () -> Minimongo.update m ~multi q u) with
             | Ok n -> if a.matched <> n then fail (Printf.sprintf "seed %d: %s %s: %d and %d" seed (Bson.to_string q) (Bson.to_string u) a.matched n)
             | Error e -> fail (Printf.sprintf "memory alone refuses %s with %d" (Bson.to_string u) e))
           | Error _ as refused when is_of_index refused -> ()
           | Error n ->
             let there = Minimongo.fetch (Minimongo.find m ~selector:q ()) and theirs = try_ (fun () -> Minimongo.update m ~multi q u) in
             let what = match theirs with Ok n -> Printf.sprintf "changes %d" n | Error n -> Printf.sprintf "refuses it with %d" n in
             if theirs <> Error n then
               fail
                 (Printf.sprintf "seed %d: the engine refuses %s %s with %d, and memory %s\n%s" seed (Bson.to_string q) (Bson.to_string u) n what (show_docs there)))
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
          let name = field () and among = if Random.int 3 = 0 then all else q in
          let values = try_ (fun () -> Engine.distinct db ?tx:!tx c name among) in
          let looked = try_ (fun () -> Query.Distinct.(values (path name)) (List.to_seq (Minimongo.fetch (Minimongo.find m ~selector:among ())))) in
          (* which of equal numbers it is depends on the index *)
          if not (Result.equal ~ok:(List.equal (fun a b -> Bson.compare a b = 0)) ~error:Int.equal values looked) then begin
            let show = function Ok l -> String.concat ", " (List.map Bson.to_string l) | Error n -> Printf.sprintf "refused %d" n in
            fail (Printf.sprintf "%s, seed %d: values of %s where %s\nengine: %s\nmemory: %s\n" name seed name (Bson.to_string among) (show values) (show looked))
          end;
          let sort = sort () and skip = if Random.int 40 = 0 then max_int else Random.int 4 in
          let limit = match Random.int 40 with 0 -> max_int | n -> n mod 6 in
          let q =
            match Random.int 6 with
            | 0 | 1 -> all
            | 2 -> next_page sort
            | 3 -> d [ ("$and", l [ next_page sort; selector 1 ]) ]
            | _ -> q
          in
          let one_by_one () = to_its_end ?tx:!tx ~most:400 (Engine.cursor db c ~sort ~skip ~limit q) (1 + Random.int 9) in
          compare_both "in parts" text (try_ one_by_one) (try_ (fun () -> Engine.find db ?tx:!tx c ~sort ~skip ~limit q));
          compare_both "sorted"
            (Printf.sprintf "%s sort %s skip %d limit %d: %s" (Bson.to_string q) (Bson.to_string sort) skip limit (Bson.to_string (Engine.explain db ~sort ~limit c q)))
            (try_ (fun () -> Engine.find db ?tx:!tx c ~sort ~skip ~limit q))
            (try_ (fun () -> Minimongo.fetch (Minimongo.find m ~selector:q ~sort ~skip ~limit ())))
        end
      done;
      end_txn (Engine.commit_txn db);
      List.iter (fun (i : Check.index) -> if i.wrong <> [] then fail (Printf.sprintf "%s, seed %d: %s: %s" name seed i.spec.name (String.concat ", " i.wrong))) (Engine.check db c).indexes;
      Eio.Switch.run (fun sw ->
          using ~sw ~log:logged (fun copy ->
              Engine.oplog_apply copy (tail db);
              let contents db = Ok (by_id (Engine.find db (Engine.collection db "t") all)) in
              compare_both "the log, done again elsewhere," "" (contents copy) (contents db))))

(* Many documents that have few values, which an index has one behind the other. *)
let different_values name indexes seed =
  with_db (fun db ->
      Random.init seed;
      let c = Engine.collection db "t" and m = Minimongo.create () in
      let value () = pick [ Bson.Null; i 1; i 2; Float 2.; s "x"; s "y"; d [ ("k", i 1) ]; d [ ("k", Null); ("m", i 1) ] ] in
      indexes db c;
      let arrays = pick ("" :: fields) in
      let of_field name = (name, if name = arrays && Random.int 3 = 0 then l [ value (); value () ] else value ()) in
      let docs = List.init 600 (fun n -> d (("_id", i n) :: List.map of_field (List.filter (fun _ -> Random.int 4 > 0) fields))) in
      let fits doc = not (List.exists (fun spec -> is_of_index (try_ (fun () -> Query.Key.entries spec doc))) (Engine.indexes c)) in
      let docs = List.filter fits docs in
      ignore (Engine.insert_many db c docs);
      List.iter (fun doc -> ignore (Minimongo.insert m doc)) docs;
      let condition () = match Random.int 4 with 0 -> value () | 1 -> d [ ("$in", l [ value (); value (); value () ]) ] | 2 -> d [ ("$gte", value ()) ] | _ -> d [ ("$ne", value ()) ] in
      for _ = 1 to 60 do
        let key = field () and selector = d (List.sort_uniq (fun (a, _) (b, _) -> compare a b) (List.init (Random.int 3) (fun _ -> (field (), condition ())))) in
        (* 2 or 2.0, whichever is found first *)
        let encoded = List.map Query.Key_codec.encode in
        check_eq (Printf.sprintf "%s, seed %d: %s of %s" name seed key (Bson.to_string selector))
          ~expected:(encoded (Minimongo.distinct m ~key ~selector ())) ~got:(encoded (Engine.distinct db c key selector));
        let sort = match Random.int 3 with 0 -> all | 1 -> d [ ("_id", pick [ up; down ]) ] | _ -> d [ (field (), pick [ up; down ]) ] in
        check_ids (Printf.sprintf "%s, seed %d: in parts, %s by %s" name seed (Bson.to_string selector) (Bson.to_string sort))
          (ids (Engine.find db c ~sort selector)) (to_its_end ~most:600 (Engine.cursor db c ~sort selector) (20 + Random.int 60))
      done)

(* more of them with BURROW_ROUNDS=1000 *)
let rounds = Option.value ~default:12 (Option.bind (Sys.getenv_opt "BURROW_ROUNDS") int_of_string_opt)

(* The values of a field are found by jumps where the keys are whole. Of a few documents all are read, so there are more than in the other test.
   How often that was so is the result. *)
let values_of_fields indexes ~arrays =
  with_db (fun db ->
      Random.init 1;
      long_ids := arrays;
      let c = Engine.collection db "t" in
      indexes db c;
      let add _ =
        let doc = without_long_ones (document ()) in
        let doc = if arrays then doc else without_arrays doc in
        match try_ (fun () -> Engine.insert db c doc) with Ok _ -> Some doc | Error _ -> None
      in
      let docs = List.filter_map add (List.init 1500 Fun.id) in
      let asked () =
        let key = field () and q = if Random.bool () then all else selector 1 in
        let matching = List.filter (Query.Matcher.matches (Query.Matcher.compile q)) docs in
        let expected = Query.Distinct.(values (path key)) (List.to_seq matching) and got = Engine.distinct db c key q in
        (* which of equal numbers it is depends on the index *)
        if not (List.equal (fun a b -> Bson.compare a b = 0) expected got) then
          fail (Printf.sprintf "%s of %s\nengine: %s\nmemory: %s\n" key (Bson.to_string q) (Bson.to_string (l got)) (Bson.to_string (l expected)));
        match Engine.plan db ~single:(Query.Grouping.of_values key) c q with Some plan when plan.each > 0 -> 1 | _ -> 0
      in
      List.fold_left (fun n () -> n + asked ()) 0 (List.init 100 ignore))

(* One document of each group is found by jumps as well. The same is asked of a collection that has no index, so all of it is read there. How
   often it was by jumps is the result. *)
let groups indexes ~arrays =
  with_db (fun db ->
      Random.init 2;
      let c = Engine.collection db "t" and plain = Engine.collection db "plain" in
      indexes db c;
      let few () : Bson.t =
        match Random.int 8 with 0 -> Null | 1 -> Float (pick [ 1.; 2. ]) | 2 -> d [ ("k", pick [ i 1; Null ]) ] | 3 when arrays -> l [ i 1; i 2 ] | _ -> i (Random.int 3)
      in
      let add n =
        let doc = d (("_id", if n mod 10 = 0 then s (string_of_int n) else i n) :: some_fields few) in
        if Result.is_ok (try_ (fun () -> Engine.insert db c doc)) then ignore (Engine.insert db plain doc)
      in
      List.iter add (List.init 1200 Fun.id);
      let names = [ "a"; "b"; "c"; "a.k"; "b.k"; "b.m" ] in
      let direction () = pick [ up; down ] and path name = s ("$" ^ name) and stage name v = d [ (name, v) ] in
      let by_id = List.sort (fun a b -> Bson.compare (Option.get (Bson.get a "_id")) (Option.get (Bson.get b "_id"))) in
      let asked () =
        let by = List.sort_uniq compare (List.init (1 + Random.int 2) (fun _ -> pick names)) and other = pick names in
        let output () = pick [ s "$$ROOT"; path (pick names); d [ ("at", path other); ("id", s "$_id") ] ] in
        (* the [_id] at the end, so that there is only one right order *)
        let rest = (if List.mem other by then [] else [ (other, direction ()) ]) @ [ ("_id", direction ()) ] in
        let all_by = let dir = direction () in List.map (fun name -> (name, dir)) by in
        let sorted = stage "$sort" (d (if Random.int 3 = 0 then rest else all_by @ rest)) in
        let one name = (name, stage (pick [ "$first"; "$first"; "$last" ]) (output ())) in
        let before, folds =
          let count = ("n", if Random.bool () then stage "$sum" (i (1 + Random.int 3)) else stage "$count" (d [])) in
          match Random.int 11 with
          | 0 -> ([], [])
          | 7 -> ([ stage "$sort" (d [ ("$natural", direction ()) ]) ], [ one "x" ])
          | 8 | 9 -> ([], [ count ])
          | 10 -> ([], [ ("x", stage (pick [ "$min"; "$max" ]) (path other)); count ])
          | 1 -> ([ stage "$sort" (d all_by) ], [])
          | 2 -> ([], [ ("x", stage (pick [ "$top"; "$bottom" ]) (d [ ("sortBy", d rest); ("output", output ()) ])) ])
          | 3 -> ([], [ ("x", stage (pick [ "$min"; "$max" ]) (path other)) ])
          | 4 -> ([ sorted ], [ one "x"; count ])
          | 5 -> ([ sorted ], [ one "x"; one "y" ])
          | _ -> ([ sorted ], [ one "x" ])
        in
        let id = match by with [ name ] when Random.bool () -> path name | _ -> d (List.mapi (fun n name -> (Printf.sprintf "k%d" n, path name)) by) in
        let q = if Random.bool () then all else selector 1 in
        let stages = (if q = all then [] else [ stage "$match" q ]) @ before @ [ stage "$group" (d (("_id", id) :: folds)) ] in
        let work = Effort.make () in
        (* which of equal numbers it is depends on the index, if any document will do *)
        let same = if before = [] || folds = [] then fun a b -> Bson.compare a b = 0 else Bson.same in
        match try_ (fun () -> by_id (Engine.aggregate db plain stages)) with
        | Error _ -> 0
        | Ok whole ->
          let ours = by_id (Engine.aggregate ~effort:work db c stages) in
          if not (List.equal same ours whole) then
            fail (Printf.sprintf "%s\nby an index:\n%s\nall read:\n%s\n" (Bson.to_string (l stages)) (show_docs ours) (show_docs whole));
          if Effort.documents work < 300 then 1 else 0
      in
      List.fold_left (fun n () -> n + asked ()) 0 (List.init 200 ignore))

(* Sums and groups of the documents that a selector lets through, against the pipeline of lib/core, which goes from one decoded document to the next. An index has
   an order of its own, so nothing is asked that depends on it. Of those that are added up where they lie none is decoded, and that is seen by what was
   allocated: how often it was so is the result. In [plain] documents there is nothing that only OCaml knows. *)
let sums indexes ~plain =
  with_db (fun db ->
      Random.init 3;
      long_ids := not plain;
      let c = Engine.collection db "t" in
      indexes db c;
      let one () = let doc = without_long_ones (document ()) in if plain then without_decimals (without_arrays doc) else doc in
      let add _ = let doc = one () in if Result.is_ok (try_ (fun () -> Engine.insert db c doc)) then Some doc else None in
      let docs = List.filter_map add (List.init 700 Fun.id) in
      let path () = s ("$" ^ field ()) in
      let fold n = (Printf.sprintf "%d" n, d [ (pick [ "$sum"; "$avg"; "$min"; "$max" ], path ()) ]) in
      let asked () =
        let q = if Random.int 3 = 0 then all else selector 1 and id = match Random.int 4 with 0 -> Bson.Null | 1 -> d [ ("x", path ()); ("y", path ()) ] | _ -> path () in
        let stages = [ d [ ("$match", q) ]; d [ ("$group", d (("_id", id) :: ("n", d [ ("$sum", i 1) ]) :: List.init (Random.int 4) fold)) ] ] in
        match try_ (fun () -> Query.Aggregate.(run (compile stages)) (List.to_seq docs)) with
        | Error _ -> 0
        | Ok expected ->
          let before = Gc.minor_words () in
          let got = Engine.aggregate db c stages in
          let allocated = Gc.minor_words () -. before in
          (* which of equal numbers it is depends on the index *)
          let same a b = List.equal (fun a b -> Bson.compare a b = 0) (by_id a) (by_id b) in
          if not (same expected got) then
            fail (Printf.sprintf "%s\nengine:\n%s\none after the other:\n%s\n" (Bson.to_string (l stages)) (show_docs (by_id got)) (show_docs (by_id expected)));
          let counted = List.fold_left (fun n doc -> match Bson.get doc "n" with Some (Bson.Int k) -> n + k | _ -> n) 0 got in
          if counted > 200 && allocated < float_of_int (counted * 40) then 1 else 0
      in
      List.fold_left (fun n () -> n + asked ()) 0 (List.init 150 ignore))

let () =
  List.iter
    (fun (name, indexes) ->
      test_unit ("sums of what matches, " ^ name) (fun () ->
          let there = sums indexes ~plain:true and others = sums indexes ~plain:false in
          check (Printf.sprintf "%d and %d where they lie" there others) (there >= 40 && others > 0));
      (* a path is looked for only if something is asked of it *)
      let enough = if String.ends_with ~suffix:"path" name || String.ends_with ~suffix:"paths" name then 2 else 10 in
      test_unit ("one of each group, " ^ name) (fun () ->
          let jumps = groups indexes ~arrays:false + groups indexes ~arrays:true in
          check (Printf.sprintf "%d by jumps" jumps) (jumps >= enough));
      test_unit ("values of fields, " ^ name) (fun () ->
          let jumps = values_of_fields indexes ~arrays:false + values_of_fields indexes ~arrays:true in
          check (Printf.sprintf "%d by jumps" jumps) (jumps >= enough));
      test_unit (name ^ " indexes") (fun () ->
          for seed = 1 to rounds do
            List.iter (fun together -> run_one name indexes seed ~arrays:(seed mod 2 = 0) ~long:(seed mod 4 < 2) ~together) [ false; true ]
          done;
          for seed = 1 to rounds / 4 do different_values name indexes seed done))
    index_sets
