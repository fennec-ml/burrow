(* A time series keeps its measurements in buckets, and answers as if they were documents. *)
open Support

let at ?(ms = 0) seconds = Bson.Date (Int64.of_int ((1000 * seconds) + ms))
let day = 1_767_225_600
let kind ?span ?expire_after () = Kind.series ~meta:"m" ?span ?expire_after "t"

let with_series ?log ?sw ?span ?expire_after f =
  let open_ f = match sw with Some sw -> using ?log ~sw f | None -> with_db ?log f in
  open_ (fun db ->
      let c = Engine.collection db "s" in
      Engine.create_collection db c ~kind:(kind ?span ?expire_after ()) ();
      f db c)

let measured ?(m = Some (i 1)) time more = d ([ ("t", time) ] @ Option.fold ~none:[] ~some:(fun m -> [ ("m", m) ]) m @ more)
let insert_all db c docs = List.iter (function Ok _ -> () | Error e -> raise e) (Engine.insert_many db c docs)
let buckets db c = (Engine.sizes db c).documents
let number what expected got = check_eq what ~show:string_of_int ~expected ~got
let yes = Bson.bool true
let no = Bson.bool false

(* ---- the same as an ordinary collection ------------------------------------------------------------------- *)

let pick l = List.nth l (Random.int (List.length l))
let some_time () = if Random.int 40 = 0 then pick [ Bson.Date Int64.min_int; Date Int64.max_int; Date 0L; Date (-1L) ] else at ~ms:(pick [ 0; 0; 500; 999 ]) (day + Random.int 20_000 - 10_000)
let some_meta () = pick [ None; Some Bson.Null; Some (i 1); Some (i 2); Some (Bson.Float 1.); Some (s "a"); Some (d [ ("r", s "x"); ("s", i (Random.int 3)) ]); Some (d [ ("s", l [ i 1; i 2 ]) ]) ]

(* An array is refused where it is indexed. *)
let has_arrays = ref true

let some_value () : Bson.t =
  match Random.int 14 with
  | 0 -> Null
  | 1 -> String (pick [ "a"; "b" ])
  | 2 when !has_arrays -> Array [ i (Random.int 4); i 9 ]
  | 3 -> Float nan
  | 4 -> Int64 (Int64.of_int (Random.int 6))
  | 5 -> Float (float_of_int (Random.int 12) /. 2.)
  | 6 -> d [ ("x", i (Random.int 3)) ]
  | 7 -> some_time ()
  | _ -> Int (Random.int 6)

let ids = ref 0

let some_measurement () =
  incr ids;
  let v = if Random.int 6 = 0 then [] else [ ("v", some_value ()) ] and w = if Random.int 2 = 0 then [] else [ ("w", i (Random.int 1000)) ] in
  measured ~m:(some_meta ()) (some_time ()) (v @ w @ [ ("_id", i !ids) ])

let rec some_selector depth =
  let compared v = let how = pick [ "$gt"; "$gte"; "$lt"; "$lte"; "$eq"; "$ne" ] in d [ (how, v) ] in
  match Random.int (if depth = 0 then 11 else 16) with
  | 0 | 1 -> d [ ("t", compared (some_time ())) ]
  | 2 -> d [ ("t", d [ ("$gte", some_time ()); ("$lt", some_time ()) ]) ]
  | 3 -> d [ ("m", Option.value ~default:Bson.Null (some_meta ())) ]
  | 4 -> d [ ("m.s", compared (i (Random.int 3))) ]
  | 5 | 6 -> d [ (pick [ "v"; "v"; "w"; "v.x" ], compared (pick [ some_value (); i (Random.int 1000) ])) ]
  | 7 -> d [ (pick [ "v"; "t"; "m" ], d [ ("$in", l [ some_value (); some_value (); some_time () ]) ]) ]
  | 8 -> d [ (pick [ "v"; "m"; "m.s"; "w"; "t" ], d [ ("$exists", Bson.Bool (Random.bool ())) ]) ]
  | 9 -> d [ (pick [ "v.x"; "v"; "t"; "_id" ], d [ ("$not", compared (some_value ())) ]) ]
  | 10 -> d [ ("$expr", d [ ("$gt", l [ s "$v"; s "$w" ]) ]) ]
  | 11 | 12 -> d [ ("$and", l [ some_selector (depth - 1); some_selector (depth - 1) ]) ]
  | 13 | 14 -> d [ ("$or", l [ some_selector (depth - 1); some_selector (depth - 1) ]) ]
  | _ -> d [ ("$nor", l [ some_selector (depth - 1) ]) ]

let by_name doc = Bson.Document (List.sort compare (Bson.fields doc))
let as_set docs = List.sort Bson.compare (List.map by_name docs)
let same_set what docs others = check_docs what (as_set docs) (as_set others)

(* A group has the value that came first, be it 1 or 1.0. *)
let same_groups what docs others = check_eq what ~show:show_docs ~equal:(List.equal Bson.equal) ~expected:(as_set docs) ~got:(as_set others)
let same_list what docs others = check_docs what (List.map by_name docs) (List.map by_name others)

let some_order () =
  let way () = if Random.bool () then up else down in
  let keys = pick [ [ "t" ]; [ "m"; "t" ]; [ "m.s"; "t" ]; [ "m" ]; [ "v" ]; [ "t"; "v" ]; [ "w"; "t" ]; [ "m.s"; "v" ] ] in
  d (List.map (fun key -> (key, way ())) keys @ [ ("_id", way ()) ])

let rec in_parts cursor =
  let docs = Engine.next cursor (1 + Random.int 7) in
  if docs = [] && Engine.at_end cursor then [] else docs @ in_parts cursor

let ask db series other =
  let selector = some_selector 2 and sort = some_order () and skip = pick [ 0; 0; 3 ] and limit = pick [ 1; 5; 1000 ] in
  let asked = Printf.sprintf "%s by %s, %d behind %d" (Bson.to_string selector) (Bson.to_string sort) limit skip in
  let or_refusal f c = try f c with Refused.Refused (n, _) -> [ d [ ("refused", i n) ] ] in
  let as_set f = same_set asked (f other) (f series) and as_list f = same_list asked (or_refusal f other) (or_refusal f series) in
  let as_groups f = same_groups asked (or_refusal f other) (or_refusal f series) in
  let as_number f = number asked (f other) (f series) in
  as_set (fun c -> Engine.find db c selector);
  as_list (fun c -> Engine.find db c ~sort ~skip ~limit selector);
  as_list (fun c -> in_parts (Engine.cursor db ~sort ~skip ~limit c selector));
  as_list (fun c -> Engine.find db c ~sort ~fields:(d [ ("v", up); ("m", up) ]) selector);
  as_number (fun c -> Engine.count db c selector);
  as_number (fun c -> Engine.count db ~most:3 c selector);
  as_groups (fun c -> List.map (fun v -> d [ ("v", v) ]) (Engine.distinct db c "m.s" selector));
  let grouped = d [ ("_id", s "$m"); ("n", d [ ("$sum", i 1) ]); ("w", d [ ("$sum", s "$w") ]); ("most", d [ ("$max", s "$t") ]) ] in
  as_groups (fun c -> Engine.aggregate db c [ d [ ("$match", selector) ]; d [ ("$group", grouped) ] ]);
  let first = d [ ("_id", s "$m"); ("first", d [ ("$first", s "$_id") ]) ] in
  as_groups (fun c -> Engine.aggregate db c [ d [ ("$match", selector) ]; d [ ("$sort", sort) ]; d [ ("$limit", i 7) ]; d [ ("$group", first) ] ])

(* the indexes that it gets in the tenth round, and one that follows has all of it too *)
let compare_with_others indexes ~arrays =
  Random.init 7;
  has_arrays := arrays;
  List.iter
    (fun span ->
      eio @@ fun sw ->
      using ~log:logged ~sw @@ fun follower ->
      with_series ~log:logged ~sw ~span (fun db series ->
          let other = Engine.collection db "o" and followed = ref 0 in
          let follow () =
            let entries = tail ~after:!followed db in
            Engine.oplog_apply follower entries;
            List.iter (fun (e : Oplog.entry) -> followed := e.lsn) entries;
            let copy = Engine.collection follower "s" in
            same_set "who follows has them" (Engine.find db series all) (Engine.find follower copy all);
            check "in each index" (Engine.index_names copy = Engine.index_names series && Check.is_sound (Engine.check follower copy))
          in
          index db other [ ("_id", up); ("m", up) ];
          for round = 1 to 25 do
            let docs = List.init (Random.int 60) (fun _ -> some_measurement ()) in
            if Random.bool () then insert_all db series docs else List.iter (fun doc -> ignore (Engine.insert db series doc)) docs;
            insert_all db other docs;
            if round = 10 then List.iter (index db series) indexes;
            if round mod 3 = 0 then begin
              let selector = some_selector 2 in
              let gone = Engine.remove db other selector in
              number "as many go" gone (Engine.remove db series selector);
              match Engine.find_and_modify db series (some_selector 1) `Remove with
              | Some doc, _, _ -> ignore (Engine.remove db other (d [ ("_id", Option.get (Bson.get doc "_id")) ]))
              | None, _, _ -> ()
            end;
            if round mod 4 = 0 then begin
              let selector = d [ ("m.s", d [ ("$gte", i 1) ]) ] and change = set [ ("m.k", i round) ] in
              let update c = Engine.update db c ~multi:true ~upsert:false selector change in
              let expected = update other and got = update series in
              check "as many change" (expected = got)
            end;
            same_set "all of them" (Engine.find db other all) (Engine.find db series all);
            for _ = 1 to 4 do ask db series other done;
            check "each index has what it should" (Check.is_sound (Engine.check db series));
            follow ()
          done))
    [ Kind.Seconds; Minutes; Every 100 ]

let%test_unit "it answers as an ordinary collection does, whatever is asked, and whatever was done before" =
  compare_with_others [ [ ("t", down) ]; [ ("m.s", up); ("w", down) ]; [ ("w", up); ("t", up) ] ] ~arrays:true

let%test_unit "and by its indexes of all that is measured" =
  compare_with_others [ [ ("v", up) ]; [ ("m.s", down); ("v", down); ("w", up) ]; [ ("v.x", up); ("t", up) ]; [ ("w", down) ] ] ~arrays:false

let%test_unit "a thousand measurements of one place are in a few buckets, however they come" =
  with_series ~span:Minutes (fun db c ->
      insert_all db c (List.init 3000 (fun n -> measured (at (day + (60 * n))) [ ("v", Bson.Float (float_of_int (n mod 17) /. 4.)) ]));
      check "few" (buckets db c <= 5);
      List.iter (fun doc -> ignore (Engine.insert db c doc)) [ measured (at (day - 100)) []; measured (at (day + 30)) []; measured (at (day + 86_300)) [] ];
      number "all are there" 3003 (Engine.count db c all);
      check "still few" (buckets db c <= 7);
      check "as they should be" (Check.is_sound (Engine.check db c)))

(* ---- as MongoDB has it ---------------------------------------------------------------------------------------- *)

let%test_unit "what comes back: the time, the meta and then the rest, with an _id only if one was given" =
  with_series (fun db c ->
      let given = [ d [ ("v", i 1); ("m", d [ ("b", l [ d [ ("z", i 1); ("a", i 2) ] ]); ("a", i 1) ]); ("_id", s "x"); ("t", at day) ]; measured ~m:None (at day) [] ] in
      insert_all db c (given @ [ List.hd given ]);
      let meta = d [ ("a", i 1); ("b", l [ d [ ("a", i 2); ("z", i 1) ] ]) ] in
      let first = d [ ("t", at day); ("m", meta); ("v", i 1); ("_id", s "x") ] in
      check_docs "the fields of the meta by their names, and the same id twice" [ first; first ] (Engine.find db c (d [ ("m", meta) ]));
      check_docs "none that is made" [ d [ ("t", at day) ] ] (Engine.find db c (d [ ("m", d [ ("$exists", no) ]) ]));
      let by_id id = Option.map Codec.decode (Engine.get db c id) in
      check "found by its id" (by_id (s "x") = Some first && by_id (s "y") = None);
      number "in one bucket for each meta" 2 (buckets db c))

let%test_unit "several with one _id come in the order that is asked for" =
  with_series (fun db c ->
      let one k = measured (at (day + k)) [ ("_id", i 1); ("v", i (7 * k mod 5)) ] in
      insert_all db c (List.map one [ 3; 1; 4; 0; 2 ]);
      let view = Engine.collection db "view" and others = Engine.collection db "others" in
      Engine.create_collection db view ~kind:(Kind.view ~on:"s" []) ();
      ignore (Engine.insert db others (d [ ("_id", i 1); ("v", i 9) ]));
      let its = d [ ("_id", i 1) ] and by way = d [ ("v", way) ] in
      let shown = String.concat " " and v doc = Option.fold ~none:"none" ~some:string_of_int (Bson.get_int doc "v") in
      let are what expected docs = check_eq what ~show:shown ~expected:(List.map string_of_int expected) ~got:(List.map v docs) in
      let sorted way = [ d [ ("$match", its) ]; d [ ("$sort", by way) ] ] in
      are "up" [ 0; 1; 2; 3; 4 ] (Engine.find db ~sort:(by up) c its);
      are "the first ones, down" [ 4; 3 ] (Engine.find db ~sort:(by down) ~limit:2 c its);
      let cursor = Engine.cursor db ~sort:(by up) c its in
      are "in parts" [ 0; 1; 2; 3; 4 ] (List.concat (List.init 3 (fun _ -> Engine.next cursor 2)));
      are "through a view" [ 4; 3; 2; 1; 0 ] (Engine.find db ~sort:(by down) view its);
      are "in a pipeline" [ 0; 1; 2; 3; 4 ] (Engine.aggregate db c (sorted up));
      are "beside others" [ 9; 4; 3; 2; 1; 0 ] (Engine.aggregate db others [ d [ ("$unionWith", d [ ("coll", s "s"); ("pipeline", l (sorted down)) ]) ] ]);
      let join = d [ ("$lookup", d [ ("from", s "s"); ("pipeline", l (sorted down)); ("as", s "found") ]) ] in
      let alone = [ d [ ("$unwind", s "$found") ]; d [ ("$replaceRoot", d [ ("newRoot", s "$found") ]) ] ] in
      are "joined to others" [ 4; 3; 2; 1; 0 ] (Engine.aggregate db others (join :: alone));
      let least = d [ ("$group", d [ ("_id", Bson.Null); ("v", d [ ("$first", s "$v") ]) ]) ] in
      are "the first of all" [ 0 ] (Engine.aggregate db c (sorted up @ [ least ])))

let%test_unit "an _id that looks like a condition is none" =
  with_series (fun db c ->
      let ids = [ i 5; d [ ("$gt", i 3) ]; Regex { pattern = "a"; options = "" }; s "xay"; d [ ("$in", l [ i 5 ]) ] ] in
      insert_all db c (List.mapi (fun n id -> measured (at (day + n)) [ ("_id", id); ("v", i n) ]) ids);
      let v_of id = Option.bind (Engine.get db c id) (fun doc -> Bson.get_int (Codec.decode doc) "v") in
      let found n id = check_eq (Bson.to_string id) ~expected:(Some n) ~got:(v_of id) in
      List.iteri found ids)

let%test_unit "what is refused leaves the others there" =
  with_series (fun db c ->
      index db c [ ("v.x", up) ];
      let array = measured (at day) [ ("v", l [ d [ ("x", i 1) ] ]) ] in
      let found = Engine.insert_many db ~ordered:false c [ measured (at day) []; d [ ("m", i 1) ]; measured (i 5) []; array; measured (at (day + 1)) [ ("v", d [ ("x", i 1) ]) ] ] in
      let code = function Ok _ -> 0 | Error (Refused.Refused (n, _)) -> n | Error e -> raise e in
      check "each by itself" (List.map code found = [ 0; 2; 2; 5930501; 0 ]);
      number "two" 2 (Engine.count db c all);
      refused 5930501 (fun () ->
          insert_all db c [ measured (at day) [ ("w", d [ ("x", l [ i 1 ]) ]) ] ];
          index db c [ ("w.x", up) ]);
      Engine.together db (fun tx ->
          ignore (Engine.insert db ~tx c (measured (at day) [ ("n", i 1) ]));
          refused 2 (fun () -> Engine.part tx (fun tx -> ignore (Engine.insert db ~tx c (measured (at day) [ ("n", i 2) ])); Engine.insert db ~tx c (d [])));
          Engine.part tx (fun tx -> ignore (Engine.insert db ~tx c (measured (at day) [ ("n", i 3) ])));
          number "seen where it was written" 2 (Engine.count db ~tx c (d [ ("n", d [ ("$exists", yes) ]) ])));
      check_raises "one that raises" (( = ) Exit) (fun () -> Engine.together db (fun tx -> ignore (Engine.insert db ~tx c (measured (at day) [])); raise Exit));
      number "all but the parts that failed" 5 (Engine.count db c all))

let%test_unit "a field that is there twice is refused, and all that came with it" =
  with_series (fun db c ->
      let twice fields = refused 12602102 (fun () -> insert_all db c [ measured (at day) []; measured (at day) fields ]) in
      List.iter twice
        [ [ ("a", i 1); ("a", i 2) ]; [ ("_id", i 1); ("a", i 1); ("_id", i 1) ]; [ ("t", at (day + 1)) ]; [ ("a", i 1); ("b", i 1); ("c", i 1); ("a", i 1) ] ];
      insert_all db c (List.init 3 (fun _ -> measured (at day) [ ("a", d [ ("x", i 1); ("x", i 2) ]); ("m", i 1) ]));
      insert_all db c [ measured (at day) [ ("b", i 1); ("a", i 1) ] ];
      number "of others none is missing" 4 (Engine.count db c all))

let%test_unit "changes are of the meta, for all that have it, and what is about more is refused" =
  with_series (fun db c ->
      insert_all db c (List.init 10 (fun n -> measured ~m:(Some (d [ ("s", i (n mod 2)) ])) (at (day + n)) [ ("v", i n) ]));
      let update ?(multi = true) ?(upsert = false) selector change = Engine.update db c ~multi ~upsert selector change in
      let odd = d [ ("m.s", i 1) ] and there = set [ ("m.at", s "x") ] in
      let done_ = update odd there in
      check "so many" (done_.matched = 5 && done_.modified = 5 && done_.upserted = None);
      check "none changes again" ((update odd there).modified = 0);
      number "found by what is new" 5 (Engine.count db c (d [ ("m.at", s "x") ]));
      List.iter
        (fun f -> refused 72 (fun () -> f ()))
        [ (fun () -> update ~multi:false odd there); (fun () -> update ~upsert:true odd there); (fun () -> update (d [ ("v", i 1) ]) there);
          (fun () -> update odd (set [ ("v", i 1) ])); (fun () -> update odd (d [ ("m", i 1) ])); (fun () -> update odd (l [ there ]));
          (fun () -> update (d [ ("$expr", yes) ]) there); (fun () -> update odd (d [ ("$rename", d [ ("m.s", s "s") ]) ])) ];
      refused 72 (fun () -> Engine.find_and_modify db c odd (`Update there));
      refused 72 (fun () -> Engine.find_and_modify db c ~sort:(d [ ("t", up) ]) odd `Remove);
      number "deletes are of what they ask" 3 (Engine.remove db c (d [ ("v", d [ ("$gte", i 7) ]) ]));
      number "one" 1 (Engine.remove db ~multi:false c all);
      check "one that comes back" (match Engine.find_and_modify db c (d [ ("v", i 5) ]) `Remove with Some it, None, _ -> Bson.get it "v" = Some (i 5) | _ -> false);
      check_eq "the others" ~show:show_docs ~expected:[ d [ ("n", i 5) ] ] ~got:(Engine.aggregate db c [ d [ ("$count", s "n") ] ]);
      check "as they should be" (Check.is_sound (Engine.check db c)))

let%test_unit "its indexes are asked for as if they were of documents" =
  with_series (fun db c ->
      insert_all db c (List.init 2000 (fun n -> measured ~m:(Some (d [ ("s", i (n mod 20)) ])) (at (day + (100 * n))) [ ("v", i n) ]));
      index db c [ ("v", down) ];
      check "as they were asked for" (List.map (fun (k : Query.Key.spec) -> Bson.to_string k.keys) (Engine.indexes c) = [ "{m: 1, t: 1}"; "{v: -1}" ]);
      let plan selector = Bson.to_string (Engine.explain db c selector) in
      let has part text = check (part ^ " in " ^ text) (Hunt_unit.contains text part) in
      has "m_1_t_1" (plan (d [ ("m", d [ ("s", i 3) ]); ("t", d [ ("$gte", at (day + 1000)) ]) ]));
      has "v_-1" (plan (d [ ("v", i 700) ]));
      let effort = Effort.make () in
      check_docs "few are read for one" [ i 700 ] (List.filter_map (fun doc -> Bson.get doc "v") (Engine.find db ~effort c (d [ ("v", i 700) ])));
      number "the bucket that has it" 1 (Effort.documents effort);
      refused 2 (fun () -> Engine.find db c ~hint:"nope" all))

(* ---- as time goes by -------------------------------------------------------------------------------------------- *)

let ago ?(hours = 0) seconds = Bson.Date (Int64.of_float ((Unix.gettimeofday () -. float_of_int ((3600 * hours) + seconds)) *. 1000.))
let values db c = List.sort compare (List.filter_map (fun doc -> Bson.get_int doc "v") (Engine.find db c all))

let%test_unit "what is too old goes, a bucket at a time" =
  with_series ~expire_after:7200 (fun db c ->
      insert_all db c (List.mapi (fun n time -> measured time [ ("v", i n) ]) [ ago ~hours:9 0; ago ~hours:5 0; ago ~hours:1 0; ago 0 ]);
      Engine.expire db;
      check "the first two" (values db c = [ 2; 3 ]));
  with_series (fun db c ->
      index db c ~expire_after:7200. ~partial:(d [ ("m", d [ ("$gt", i 1) ]) ]) [ ("t", up) ];
      insert_all db c (List.init 4 (fun n -> measured ~m:(Some (i n)) (ago ~hours:9 0) [ ("v", i n) ]));
      Engine.expire db;
      check "only those that the index is about" (values db c = [ 0; 1 ]))

let%test_unit "other times than ours" =
  with_series (fun db c ->
      let times = [ Int64.min_int; -1L; 0L; 1L; -62_135_596_800_000L; 253_402_300_799_999L; Int64.max_int ] in
      insert_all db c (List.map (fun time -> measured (Date time) []) times);
      let found ?selector:(selector = all) way = List.map (fun doc -> Bson.get doc "t") (Engine.find db c ~sort:(d [ ("t", way) ]) selector) in
      let sorted = List.map (fun time -> Some (Bson.Date time)) (List.sort Int64.compare times) in
      check "in their order" (found up = sorted && found down = List.rev sorted);
      check "from one on" (found ~selector:(d [ ("t", d [ ("$gt", Bson.Date 1L) ]) ]) up = List.filteri (fun n _ -> n > 4) sorted))

(* ---- with the others ----------------------------------------------------------------------------------------------- *)

let%test_unit "nobody hears of buckets" =
  with_db ~log:logged (fun db ->
      let c = Engine.collection db "s" and heard = ref 0 in
      let stop = Engine.watch db c (fun _ -> incr heard) in
      Engine.create_collection db c ~kind:(kind ()) ();
      insert_all db c (List.init 5 (fun n -> measured (at (day + n)) [ ("_id", i n) ]));
      number "who was there before it was a series" 0 !heard;
      stop ();
      refused 166 (fun () -> Engine.watch db c ignore);
      refused 166 (fun () -> Engine.observe db c (Backend.query ()) ignore);
      check "in the log it is no collection's" (List.for_all (fun (e : Oplog.entry) -> e.uuid = "") (tail db));
      check "to bytes and back" (List.map (fun e -> Oplog.decode (Oplog.encode e)) (tail db) = tail db))

let%test_unit "a pipeline writes into one, and makes it" =
  with_db ~name:"db" (fun db ->
      let from = Engine.collection db "from" and into = Engine.collection db "into" in
      insert_all db from (List.init 5 (fun n -> measured (at (day + n)) [ ("_id", i n) ]));
      let out ?(options = [ ("timeField", s "t"); ("metaField", s "m") ]) () = d [ ("$out", d [ ("db", s "db"); ("coll", s "into"); ("timeseries", d options) ]) ] in
      let write stages = ignore (Engine.aggregate db from stages) in
      write [ out () ];
      number "one that is made" 5 (Engine.count db into all);
      number "a bucket" 1 (buckets db into);
      write [ d [ ("$limit", i 2) ]; out () ];
      number "other contents" 2 (Engine.count db into all);
      refused 7406103 (fun () -> write [ out ~options:[ ("timeField", s "t") ] () ]);
      refused 2 (fun () -> write [ d [ ("$unset", s "t") ]; out () ]);
      refused 1074330 (fun () -> write [ d [ ("$merge", s "into") ] ]);
      number "none of these changes it" 2 (Engine.count db into all);
      Engine.create_collection db (Engine.collection db "plain") ();
      refused 7268700 (fun () -> write [ d [ ("$out", d [ ("db", s "db"); ("coll", s "plain"); ("timeseries", d [ ("timeField", s "t") ]) ]) ] ]))

(* Each field has to be found among those that the bucket has. *)
let%test_unit "measurements of very many fields" =
  let fields n = List.init n (fun k -> (Printf.sprintf "f%d" k, i k)) and sorted doc = d (List.sort compare (Bson.fields doc)) in
  let is_third = function "_id", _ -> true | _, Bson.Int k -> k mod 3 = 0 | _ -> false in
  let thirds = List.filter is_third (fields 20_000) in
  let holds what docs ~in_buckets =
    with_series (fun db c ->
        List.iter (fun doc -> ignore (Engine.insert db c doc)) docs;
        check_docs what (List.map sorted docs) (List.map sorted (Engine.find db c (d [])));
        let some = Engine.find db c (d []) ~fields:(d (List.map (fun (name, _) -> (name, i 1)) thirds)) in
        check_docs (what ^ ": some of them") (List.map (fun doc -> sorted (d (List.filter is_third (Bson.fields doc)))) docs) (List.map sorted some);
        number (what ^ ": buckets") in_buckets (buckets db c))
  in
  let measured k more = measured (at (day + k)) (("_id", i k) :: more) in
  holds "in one order and in another" [ measured 1 (fields 300); measured 2 (List.rev (fields 300)); measured 3 (fields 200) ] ~in_buckets:1;
  holds "as many as nobody has" [ measured 1 (fields 20_000); measured 2 (fields 20_000) ] ~in_buckets:2

let%test_unit "a bucket that is damaged says so" =
  let read ~least ~greatest = Bucket.of_document (d [ ("_id", i 1); ("control", d [ ("count", i 1); ("min", d least); ("max", d greatest) ]) ]) in
  check "one that is well" (List.length (read ~least:[ ("t", i 1); ("x", i 1) ] ~greatest:[ ("t", i 2); ("x", i 3) ]).ranges = 2);
  check_raises "one without a greatest value" (( = ) Store.Damaged) (fun () -> read ~least:[ ("t", i 1); ("x", i 1) ] ~greatest:[ ("t", i 2) ])

let%test_unit "a bucket that says it has more than fit into one is damaged" =
  let says n = Bucket.count_in (d [ ("control", d [ ("count", i n) ]) ]) in
  number "a full one" 1000 (says 1000);
  List.iter (fun n -> check_raises (string_of_int n) (( = ) Store.Damaged) (fun () -> says n)) [ 1001; 1 lsl 20; -1 ]
