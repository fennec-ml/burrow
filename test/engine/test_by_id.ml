(* Behind the values of an entry comes the _id of its document, so every index is one on that as well, as if it were its last field. What is asked of it is known
   without the document, and the entries of one value are in its order. *)
open Support

let n = 6000
let message id k = d [ ("_id", id); ("room", i (k mod 3)); ("kind", i (k mod 7)); ("at", i (k / 4)); ("tags", l [ i (k mod 3); i (k mod 5) ]); ("mail", s (string_of_int k)) ]
let but v = d [ ("$ne", v) ]
let in_any_order docs = List.sort (fun a b -> compare (ids [ a ]) (ids [ b ])) docs
let check_all what expected got = check_docs what (in_any_order expected) (in_any_order got)

(* Eight bytes of two keys are compared at a time, and behind the end of the shorter one there are none: so there are many that begin alike, and some with a
   zero. *)
let%test_unit "any _id is found, and none that is not there" =
  Random.init 18;
  let text () = String.init (Random.int 20) (fun _ -> match Random.int 12 with 0 -> 'b' | 1 -> '\000' | _ -> 'a') in
  let any () : Bson.t =
    match Random.int 6 with
    | 0 -> i (Random.bits () lsr Random.int 30)
    | 1 -> Binary { subtype = 0; data = text () }
    | 2 -> d [ ("a", s (text ())) ]
    | _ -> s (text ())
  in
  let all = List.sort_uniq compare (List.init 4000 (fun _ -> any ())) in
  let there, others = List.partition (fun _ -> Random.bool ()) all in
  with_docs (List.map (fun v -> d [ ("_id", v); ("k", v) ]) there) (fun db c ->
      index db c [ ("k", up) ];
      let found name q = List.sort compare (List.map (fun doc -> Option.get (Bson.get doc "_id")) (Engine.find db c (d [ (name, q) ]))) in
      let by name =
        check ("each by " ^ name) (List.for_all (fun v -> found name v = [ v ]) there);
        check ("what is not there, by " ^ name) (List.for_all (fun v -> found name v = []) others);
        for _ = 1 to 100 do
          let some = List.filter (fun _ -> Random.int 40 = 0) all in
          check ("many by " ^ name) (found name (d [ ("$in", l some) ]) = List.filter (fun v -> List.mem v some) there)
        done
      in
      List.iter by [ "_id"; "k" ])

let%test_unit "a page of one room reads a page" =
  let docs = List.init n (fun k -> message (i k) k) in
  let through keys =
    with_docs docs (fun db c ->
        index db c keys;
        let page q dir =
          let sort = d [ ("_id", dir) ] and what = Printf.sprintf "%s by %s" (Bson.to_string (d q)) (name_of keys) in
          let found, read, looked_at = looking (fun effort -> Engine.find db ~effort ~sort ~limit:20 c (d q)) in
          check_docs what (expected ~sort ~limit:20 docs q) found;
          check (Printf.sprintf "%s: %d entries and %d documents" what read looked_at) (read <= 60 && looked_at <= 20);
          let q = d q in
          check_docs (what ^ ", in parts") (Engine.find db ~sort c q) (to_its_end (Engine.cursor db c ~sort q) 70)
        in
        page [ ("room", i 1); ("_id", d [ ("$lt", i 2500) ]) ] down;
        page [ ("room", i 1); ("_id", d [ ("$gt", i 2500) ]) ] up;
        page [ ("room", i 1); ("_id", d [ ("$gt", i 2500); ("$lt", i 5000) ]) ] down;
        page [ ("room", i 1); ("_id", d [ ("$nin", l [ i 5998; i 5992 ]) ]) ] down;
        page [ ("room", d [ ("$in", l [ i 0; i 2 ]) ]); ("_id", d [ ("$lt", i 2500) ]) ] down)
  in
  List.iter through [ [ ("room", up) ]; [ ("room", down) ]; [ ("$**", up) ] ];
  with_docs docs (fun db c ->
      let page keys q =
        let sort = d [ ("_id", down) ] and hint = name_of keys in
        index db c keys;
        let found, read, _ = looking (fun effort -> Engine.find db ~effort ~hint ~sort ~limit:20 c (d q)) in
        let what = Printf.sprintf "%s by %s: %d entries" (Bson.to_string (d q)) hint read in
        check_docs what (expected ~sort ~limit:20 docs q) found;
        check what (read <= 60)
      in
      page [ ("room", s "hashed") ] [ ("room", i 1); ("_id", d [ ("$lt", i 2500) ]) ];
      (* two rooms merged by the _id, of which there are several *)
      page [ ("room", up) ] [ ("room", d [ ("$in", l [ i 0; i 2 ]) ]); ("_id", d [ ("$in", l (List.init 300 (fun k -> i (5000 + k)))) ]) ])

let%test_unit "what is said of the _id is known from the entry" =
  let docs = List.init n (fun k -> message (i k) k) in
  with_docs docs (fun db c ->
      List.iter (index db c) [ [ ("at", up) ]; [ ("kind", down); ("room", up) ]; [ ("tags", up) ] ];
      index ~unique:true db c [ ("mail", up) ];
      let count ?(entries = max_int) q =
        let found, read, looked_at = looking (fun effort -> Engine.count db ~effort c (d q)) in
        let what = Bson.to_string (d q) in
        check_eq what ~show:string_of_int ~expected:(List.length (expected docs q)) ~got:found;
        check (Printf.sprintf "%s: %d entries and %d documents" what read looked_at) (looked_at = 0 && read <= entries)
      in
      count [ ("mail", s "77"); ("_id", but (i 77)) ] ~entries:1;
      count [ ("mail", s "77"); ("_id", but (i 78)) ] ~entries:2;
      count [ ("at", d [ ("$gte", i 100); ("$lt", i 200) ]); ("_id", but (i 500)) ];
      count [ ("at", d [ ("$gte", i 100); ("$lt", i 200) ]); ("_id", d [ ("$gt", i 700) ]) ];
      (* to the first of these in each of the seven groups *)
      count [ ("kind", d [ ("$gte", i 0) ]); ("room", i 1); ("_id", d [ ("$gt", i 4000) ]) ] ~entries:1000;
      count [ ("tags", i 2); ("_id", d [ ("$lt", i 3000) ]) ])

let%test_unit "an _id that has lost its end is asked of the document" =
  let long k = s (String.make 700 'i' ^ string_of_int k) in
  let docs = List.init 200 (fun k -> message (if k mod 2 = 0 then long k else s (string_of_int k)) k) in
  with_docs docs (fun db c ->
      index db c [ ("room", up) ];
      let ask condition =
        let q = [ ("room", i 1); ("_id", condition) ] in
        check_all (Bson.to_string (d q)) (expected docs q) (Engine.find db c (d q))
      in
      List.iter ask [ d [ ("$lt", long 50) ]; d [ ("$gte", long 50) ]; but (long 50); d [ ("$gt", s "5") ]; but (s "5"); d [ ("$nin", l [ long 7; long 10; s "13" ]) ] ])

(* The values are in an index by its own collation, the ids behind them by that of the collection, and who asks can have a third one. *)
let%test_unit "an _id that is a text goes by the collation of the collection" =
  let docs =
    List.mapi (fun k name -> d [ ("_id", s name); ("a", s (if k mod 2 = 0 then "X" else "x")); ("b", i (k mod 2)) ]) [ "Anna"; "anne"; "Berta"; "berti"; "Carl"; "carla"; "Dora"; "dorian" ]
  in
  let any_case = Some (d [ ("locale", s "en"); ("strength", i 2) ]) and bytes = Some (d [ ("locale", s "simple") ]) in
  let conditions =
    [ d [ ("$gt", s "anne") ]; d [ ("$lt", s "BERTI") ]; but (s "carla"); but (s "CARLA"); d [ ("$in", l [ s "ANNE"; s "dorian" ]) ]; d [ ("$gte", s "Carl"); ("$lte", s "dora") ] ]
  in
  let in_one_with usual =
    with_db (fun db ->
        let c = Engine.collection db "t" in
        Option.iter (Engine.ensure_collation db c) usual;
        ignore (Engine.insert_many db c docs);
        let by name collation = Engine.ensure_index db c ~name ~keys:(d [ (name, up) ]) ?collation ~unique:false ~sparse:false in
        by "a" any_case;
        by "b" bytes;
        let ask collation q sort =
          let vars = Query.Vars.make ?collation [] and by = Option.map (fun by -> [ by ]) (if collation = None then usual else collation) in
          let matching = List.filter (Query.Matcher.matches (Query.Matcher.compile ~vars:(Query.Vars.make ?collation:(Option.map List.hd by) []) (d q))) docs in
          let what = String.concat ", " (List.map Bson.to_string (d q :: sort :: List.filter_map Fun.id [ collation; usual ])) in
          let found hint = Engine.find db ~vars ?hint ~sort ~limit:5 c (d q) in
          let expected = Query.Sorter.sort_by ~limit:5 (Query.Sorter.compile ~vars:(Query.Vars.make ?collation:(Option.map List.hd by) []) sort) Fun.id (List.to_seq matching) in
          List.iter (fun hint -> check_docs what expected (found hint)) [ None; Some "a"; Some "b"; Some "_id_" ]
        in
        let each f = List.iter (fun condition -> List.iter (fun collation -> f condition collation) [ None; any_case; bytes ]) conditions in
        each (fun condition collation ->
            List.iter
              (fun sort -> ask collation [ ("a", s "x"); ("_id", condition) ] sort; ask collation [ ("b", i 1); ("_id", condition) ] sort)
              [ d [ ("_id", up) ]; d [ ("_id", down) ] ]))
  in
  List.iter in_one_with [ None; any_case ]

(* What lies behind a key there is the _id of a bucket, which has a time in it. That of a measurement is a field like any other. *)
let%test_unit "the _id of a measurement is not that of its bucket" =
  let minute k = Bson.Date (Int64.of_int (1_767_225_600_000 + (k * 60_000))) in
  let docs = List.init 3000 (fun k -> d [ ("t", minute k); ("m", i (k mod 3)); ("_id", i k); ("a", i (k mod 10)) ]) in
  with_db (fun db ->
      let c = Engine.collection db "s" in
      Engine.create_collection db c ~kind:(Kind.series ~meta:"m" "t") ();
      ignore (Engine.insert_many db c docs);
      List.iter (index db c) [ [ ("m", up) ]; [ ("a", up) ] ];
      let ask q = check_all (Bson.to_string (d q)) (expected docs q) (Engine.find db c (d q)) in
      List.iter ask
        [ [ ("m", i 1); ("_id", d [ ("$lt", i 700) ]) ]; [ ("m", i 1); ("_id", but (i 700)) ]; [ ("a", i 3); ("_id", d [ ("$gte", i 2900) ]) ]; [ ("m", i 1); ("a", i 4); ("_id", i 1024) ] ];
      (* the time says from which bucket on *)
      let late = [ ("m", i 1); ("t", d [ ("$gte", minute 2900) ]) ] in
      ask late;
      let _, read, _ = looking (fun effort -> Engine.find db ~effort ~hint:"m_1" c (d late)) and _, all, _ = looking (fun effort -> Engine.find db ~effort ~hint:"m_1" c (d [ ("m", i 1) ])) in
      check (Printf.sprintf "%d entries of %d" read all) (10 * read < all))

let%test_unit "near a place, but not the one that somebody stands at" =
  let place k = d [ ("type", s "Point"); ("coordinates", l [ Bson.Float (13. +. (float_of_int (k mod 60) /. 1000.)); Float (52. +. (float_of_int (k / 60) /. 1000.)) ]) ] in
  let docs = List.init 3000 (fun k -> d [ ("_id", i k); ("loc", place k); ("a", i (k mod 2)) ]) in
  with_docs docs (fun db c ->
      index db c [ ("loc", s "2dsphere") ];
      let near = d [ ("$near", d [ ("$geometry", place 1530) ]) ] and around = d [ ("$geoWithin", d [ ("$centerSphere", l [ l [ Bson.Float 13.03; Float 52.025 ]; Float 0.0003 ]) ]) ] in
      let nearest q = Engine.find db c ~limit:5 (d q) in
      check_ids "the nearest" (ids (List.filteri (fun k _ -> k > 0) (Engine.find db c ~limit:6 (d [ ("loc", near) ])))) (nearest [ ("loc", near); ("_id", but (i 1530)) ]);
      let of_all q = ids (List.sort (fun a b -> Bson.compare a b) (Engine.find db c ~hint:"_id_" (d q))) and found q = List.sort Bson.compare (Engine.find db c (d q)) in
      List.iter (fun condition -> let q = [ ("loc", around); ("_id", condition) ] in check_ids (Bson.to_string condition) (of_all q) (found q)) [ but (i 1530); d [ ("$gt", i 1530) ]; d [ ("$lt", i 1500) ] ])
