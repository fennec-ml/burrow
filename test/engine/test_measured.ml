(* The indexes of a time series on what was measured: they lead to the buckets that have it. *)
open Support

let at n = Bson.Date (Int64.of_int (1_767_225_600_000 + (1000 * n)))

let with_series f =
  with_db (fun db ->
      let c = Engine.collection db "s" in
      Engine.create_collection db c ~kind:(Kind.series ~meta:"m" "t") ();
      f db c)

let insert_all db c docs = List.iter (function Ok _ -> () | Error e -> raise e) (Engine.insert_many db c docs)
let number what expected got = check_eq what ~show:string_of_int ~expected ~got
let ids docs = List.filter_map (fun doc -> Bson.get_int doc "_id") docs
let same_ids what expected got = check_eq what ~show:(fun l -> String.concat " " (List.map string_of_int l)) ~expected ~got

let looked_at db c find =
  let effort = Effort.make () in
  let found = find ~effort db c in
  (found, Effort.documents effort)

let%test_unit "one on the _id is as any other" =
  with_series (fun db c ->
      insert_all db c (List.init 5000 (fun n -> d [ ("t", at n); ("m", i (n mod 50)); ("_id", i n) ]));
      let find ?hint selector = looked_at db c (fun ~effort db c -> Engine.find db ~effort ?hint c (d [ ("_id", selector) ])) in
      check "none is there from the beginning" (Engine.index_names c = [ "m_1_t_1" ] && Engine.on_id c = None);
      number "so all are looked at" (Engine.sizes db c).documents (snd (find (i 777)));
      index db c [ ("_id", up) ];
      index db c [ ("_id", up) ];
      check "now there is one, and it is no mistake to ask for it again" (Engine.index_names c = [ "m_1_t_1"; "_id_1" ]);
      let found, documents = find (i 777) in
      check_docs "the one" [ d [ ("t", at 777); ("m", i 27); ("_id", i 777) ] ] found;
      number "by one bucket" 1 documents;
      same_ids "by its name" [ 4998; 4999 ] (List.sort compare (ids (fst (find ~hint:"_id_1" (d [ ("$gt", i 4997) ])))));
      refused 2 (fun () -> Engine.ensure_index db c ~name:"_id_" ~keys:(d [ ("_id", up) ]) ~unique:false ~sparse:false);
      index db c [ ("_id", down) ];
      Engine.drop_index db c ~name:"_id_1";
      number "or from the other end" 1 (snd (find (i 777)));
      check "each has what it should" (Check.is_sound (Engine.check db c)))

let%test_unit "it comes back with the file, and with the log" =
  let c db = Engine.collection db "s" in
  let make db =
    Engine.create_collection db (c db) ~kind:(Kind.series ~meta:"m" "t") ();
    index db (c db) [ ("_id", up) ];
    insert_all db (c db) [ d [ ("t", at 1); ("_id", i 1) ]; d [ ("t", at 2); ("_id", i 2) ] ]
  in
  let there what db =
    check_eq what ~show:(String.concat " ") ~expected:[ "_id_1"; "m_1_t_1" ] ~got:(List.sort compare (Engine.index_names (c db)));
    same_ids what [ 2 ] (ids (Engine.find db ~hint:"_id_1" (c db) (d [ ("_id", i 2) ])))
  in
  let dir = directory () in
  with_db ~dir make;
  with_db ~dir (there "with the file");
  with_db ~log:logged (fun db ->
      make db;
      let entries = tail db in
      with_db ~log:logged (fun other ->
          Engine.oplog_apply other entries;
          there "with the log" other;
          Engine.drop_index db (c db) ~name:"_id_1";
          Engine.oplog_apply other (tail db);
          check "and goes with it" (Engine.index_names (c other) = [ "m_1_t_1" ])))

(* ---- places ------------------------------------------------------------------------------------------------- *)

let point x y = d [ ("type", s "Point"); ("coordinates", l [ Bson.Float x; Bson.Float y ]) ]
let pair x y = l [ Bson.Float x; Bson.Float y ]
let around ?(least = 0.) most x y = [ ("near", point x y); ("key", s "p"); ("distanceField", s "far"); ("spherical", Bson.Bool true); ("minDistance", Bson.Float least); ("maxDistance", Bson.Float most) ]

let%test_unit "places are found as those of documents are, and from near to far" =
  Random.init 11;
  let some range = Random.float (2. *. range) -. range in
  let place () : (string * Bson.t) list =
    let x = 10. +. some 3. and y = 50. +. some 2. in
    match Random.int 12 with 0 -> [] | 1 -> [ ("p", Null) ] | 2 | 3 -> [ ("p", pair x y) ] | _ -> [ ("p", point x y) ]
  in
  let docs from = List.init 700 (fun n -> d ([ ("_id", i (from + n)); ("t", at (7 * n)); ("m", i (n mod 5)); ("v", i (Random.int 9)) ] @ place ())) in
  with_series (fun db series ->
      let other = Engine.collection db "o" in
      index db other [ ("p", s "2dsphere") ];
      let ask () =
        let x = 10. +. some 4. and y = 50. +. some 3. and more = if Random.bool () then [] else [ ("v", d [ ("$lt", i 5) ]) ] in
        let within shape = d (("p", d [ ("$geoWithin", d [ shape ]) ]) :: more) in
        let corner a b = pair (x +. a) (y +. b) in
        let polygon = d [ ("type", s "Polygon"); ("coordinates", l [ l [ corner 0. 0.; corner 1. 0.; corner 1.2 0.8; corner 0. 0.9; corner 0. 0. ] ]) ] in
        let as_set selector = same_ids (Bson.to_string selector) (List.sort compare (ids (Engine.find db other selector))) (List.sort compare (ids (Engine.find db series selector))) in
        as_set (within ("$centerSphere", l [ pair x y; Bson.Float (Random.float 0.02) ]));
        as_set (within ("$geometry", polygon));
        as_set (d (("p", d [ ("$geoIntersects", d [ ("$geometry", polygon) ]) ]) :: more));
        let near = around ~least:(Random.float 50_000.) (50_000. +. Random.float 200_000.) x y in
        let as_list stages =
          let told c = List.map Bson.to_string (Engine.aggregate db c (d [ ("$geoNear", d near) ] :: stages @ [ d [ ("$project", d [ ("far", up) ]) ] ])) in
          check_eq "from near to far" ~show:(String.concat " ") ~expected:(told other) ~got:(told series)
        in
        as_list [];
        as_list [ d [ ("$match", d more) ]; d [ ("$skip", i 2) ]; d [ ("$limit", i 9) ] ];
        as_list [ d [ ("$group", d [ ("_id", s "$m"); ("far", d [ ("$first", s "$far") ]) ]) ]; d [ ("$sort", d [ ("_id", up) ]) ] ];
        as_list [ d [ ("$count", s "far") ] ]
      in
      let write from = let docs = docs from in insert_all db series docs; insert_all db other docs in
      write 0;
      for _ = 1 to 10 do ask () done;
      index db series [ ("p", s "2dsphere") ];
      for _ = 1 to 20 do ask () done;
      write 1000;
      ignore (Engine.remove db series (d [ ("v", i 3) ]), Engine.remove db other (d [ ("v", i 3) ]));
      for _ = 1 to 20 do ask () done;
      let _, documents = looked_at db series (fun ~effort db c -> Engine.aggregate db ~effort c [ d [ ("$geoNear", d (around 5_000. 10.001 50.001)) ] ]) in
      check (Printf.sprintf "%d of %d buckets" documents (Engine.sizes db series).documents) (documents * 3 < (Engine.sizes db series).documents);
      check "the index has what it should" (Check.is_sound (Engine.check db series)))

let%test_unit "what is no point is refused, alone and at once" =
  with_series (fun db c ->
      index db c [ ("p", s "2dsphere"); ("v", up) ];
      let measured n p = d [ ("_id", i n); ("t", at n); ("p", p) ] in
      let line = d [ ("type", s "LineString"); ("coordinates", l [ pair 0. 0.; pair 1. 1. ]) ] in
      let given = [ point 1. 1.; s "x"; line; pair 2. 2.; point 200. 1.; pair 1. 95.; l [ point 1. 1. ]; Bson.Null; point 3. 3. ] in
      let code = function Ok _ -> 0 | Error (Refused.Refused (n, _)) -> n | Error e -> raise e in
      check "each by itself" (List.map code (Engine.insert_many db ~ordered:false c (List.mapi measured given)) = [ 0; 183934; 183493; 0; 183934; 167551; 183934; 0; 0 ]);
      same_ids "the others are there" [ 0; 3; 7; 8 ] (List.sort compare (ids (Engine.find db c all)));
      refused 5930501 (fun () -> insert_all db c [ d [ ("t", at 1); ("p", point 1. 1.); ("v", l [ i 1 ]) ] ]);
      Engine.drop_index db c ~name:(List.nth (Engine.index_names c) 1);
      insert_all db c [ measured 9 line ];
      refused 183493 (fun () -> index db c [ ("p", s "2dsphere") ]);
      check "and no index is left" (Engine.index_names c = [ "m_1_t_1" ]))

let%test_unit "only a pipeline can ask for what is near" =
  with_series (fun db c ->
      insert_all db c [ d [ ("t", at 1); ("m", d [ ("p", point 1. 1.) ]); ("p", point 1. 1.) ] ];
      let near field = d [ (field, d [ ("$nearSphere", d [ ("$geometry", point 1. 1.) ]) ]) ] in
      List.iter
        (fun field ->
          refused 5626500 (fun () -> Engine.find db c (near field));
          refused 5626500 (fun () -> Engine.count db c (near field));
          refused 5626500 (fun () -> Engine.distinct db c "t" (near field));
          refused 5626500 (fun () -> Engine.remove db c (near field)))
        [ "p"; "m.p" ];
      let ask options = Engine.aggregate db c [ d [ ("$geoNear", d (("near", point 1. 1.) :: options)) ] ] in
      refused 5892921 (fun () -> ask [ ("distanceField", s "far") ]);
      refused 1938439 (fun () -> ask [ ("key", s "p"); ("query", d [ ("v", i 1) ]) ]);
      refused 5860208 (fun () -> ask [ ("key", s "p"); ("includeLocs", s "where") ]);
      let of_the_meta () = ask [ ("key", s "m.p"); ("distanceField", s "far"); ("includeLocs", s "where"); ("query", d []) ] in
      refused 291 of_the_meta;
      index db c [ ("m.p", s "2dsphere") ];
      check "all of a bucket are as far away as their meta" (List.map (fun doc -> Bson.get doc "far") (of_the_meta ()) = [ Some (Bson.Float 0.) ]))

let%test_unit "it is taken whenever fewer buckets are opened so" =
  Random.init 9;
  with_series (fun db c ->
      let sensors = 1500 in
      let measure k = d [ ("t", at (k mod 7)); ("m", i (k mod sensors)); ("state", s (if k mod sensors mod 3 = 0 then "off" else "on")); ("v", Bson.Float (Random.float 1.)) ] in
      insert_all db c (List.init (4 * sensors) measure);
      List.iter (index db c) [ [ ("state", up) ]; [ ("v", up) ] ];
      let reads what buckets q ~by_index =
        let effort = Effort.make () in
        ignore (Engine.find db ~effort c (d [ q ]));
        number what buckets (Effort.documents effort);
        let is_by_index (look : Effort.look) = List.for_all (fun (scan : _ Query.Plan.scan) -> scan.source <> Records) look.plan.scans in
        check (what ^ ", by an index or not") (List.for_all is_by_index (Effort.looks effort) = by_index)
      in
      reads "a third" (sensors / 3) ("state", s "off") ~by_index:true;
      reads "in nearly each of them" sensors ("v", d [ ("$gt", Bson.Float 0.3) ]) ~by_index:false)
