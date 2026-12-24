(* Counts, values and groups out of the columns of an index are the same as out of the documents, whatever is written meanwhile, and by whom. Beside each
   collection that has such an index is one with the same documents and none. *)
open Support

let pick l = List.nth l (Random.int (List.length l))
let stage name v = d [ (name, v) ]
let sum v = stage "$sum" v
let columns ?(name = "columns") db c paths =
  let options = [ ("wildcardProjection", d (List.map (fun path -> (path, up)) paths)) ] in
  Engine.ensure_index db c ~name ~keys:(d [ ("$**", s "columnstore") ]) ~unique:false ~sparse:false ~options

let is_of_columns (look : Effort.look) = match look.plan.scans with [ { source = Entries { spec = { kind = Columns; _ }; _ }; _ } ] -> true | _ -> false

(* the name of the one that was read, or nothing *)
let read_by effort =
  let name (look : Effort.look) = match look.plan.scans with [ { source = Entries { spec = { kind = Columns; name; _ }; _ }; _ } ] -> Some name | _ -> None in
  Option.value ~default:"" (List.find_map name (Effort.looks effort))

let is_read what expected effort = check_eq (what ^ ": the index") ~show:Fun.id ~expected ~got:(read_by effort)

(* so few that blocks are made of some documents, too *)
let with_few_notes f =
  let some = !Catalog.some_notes in
  Catalog.some_notes := 40;
  Fun.protect ~finally:(fun () -> Catalog.some_notes := some) f

(* how many notes there are in the index of this collection, while nobody has the database *)
let notes_in dir name =
  let found = ref 0 in
  eio (fun _ ->
      let store = Store.open_ ~durability:No_sync dir in
      let { Write.catalog; _ } = Write.open_ ~bell:(Bell.make ()) store in
      let work = Catalog.work catalog (Store.begin_write store) in
      let index = List.find (fun (i : Catalog.index) -> i.spec.kind = Columns) (Catalog.collection catalog name).indexes in
      found := Store.notes work.txn (Catalog.to_read work index);
      Store.abort work.txn;
      Store.close store);
  !found

let are_few what ~documents notes = check (Printf.sprintf "%s: %d notes" what notes) (notes <= !Catalog.some_notes + (documents / 128))

let is_sound db c = List.iter (fun (i : Check.index) -> if i.wrong <> [] then fail (i.spec.name ^ ": " ^ String.concat ", " i.wrong)) (Engine.check db c).indexes

(* ---- random ones ------------------------------------------------------------------------------------------ *)

let fields = [ "a"; "b"; "c"; "e.f" ]
let others = [ "x"; "a.k"; "e" ]
let any () = pick [ Bson.Null; i 3; Float 2.5; s "x"; s (String.make 1200 'l'); l [ i 1; i 2 ]; l []; d [ ("k", i 1) ]; l [ d [ ("k", i 1) ]; d [ ("k", i 2) ] ]; Decimal128 "2.50"; Bool true ]
let usual = function
  | "a" -> i (Random.int 9)
  | "b" -> s (pick [ "berlin"; "Berlin"; "paris"; "a town with a longer name"; "rome" ])
  | "c" -> Bson.Float (float_of_int (Random.int 40) /. 4.)
  | _ -> Bson.Date (Int64.of_int (Random.int 5))

let value name = if Random.int 12 = 0 then any () else usual name

let document id =
  let plain = List.filter_map (fun name -> if Random.int 8 = 0 then None else Some (name, value name)) [ "a"; "b"; "c"; "x" ] in
  let inner () = d [ ("f", value "e.f") ] in
  let e = match Random.int 12 with 0 -> [] | 1 -> [ ("e", l [ inner (); inner () ]) ] | 2 -> [ ("e", i 1) ] | _ -> [ ("e", inner ()) ] in
  d ((("_id", i id) :: plain) @ e)

let condition name =
  let v () = if Random.int 5 = 0 then any () else usual name in
  match Random.int 7 with
  | 0 | 1 -> v ()
  | 2 -> d [ ("$gt", v ()) ]
  | 3 -> d [ ("$gte", v ()); ("$lt", v ()) ]
  | 4 -> d [ ("$in", l [ v (); v (); v () ]) ]
  | 5 -> d [ ("$ne", v ()) ]
  | _ -> d [ ("$exists", Bool (Random.bool ())) ]

let rec selector depth =
  let name () = if Random.int 8 = 0 then pick others else pick fields in
  match Random.int 8 with
  | 0 -> all
  | 1 when depth > 0 -> d [ ("$or", l [ selector 0; selector 0 ]) ]
  | 2 -> d [ ("$expr", d [ (pick [ "$gt"; "$eq"; "$lte" ], l [ s ("$" ^ name ()); d [ ("$literal", usual (pick fields)) ] ]) ]) ]
  | 3 | 4 -> d (List.sort_uniq (fun (a, _) (b, _) -> compare a b) (List.init 2 (fun _ -> let name = name () in (name, condition name))))
  | _ -> let name = name () in d [ (name, condition name) ]

let path () = s ("$" ^ if Random.int 10 = 0 then pick others else pick fields)

let stages q =
  let fold n = (Printf.sprintf "f%d" n, stage (pick [ "$sum"; "$avg"; "$min"; "$max"; "$first"; "$last" ]) (if Random.int 12 = 0 then s "$$ROOT" else path ())) in
  let id = match Random.int 6 with 0 -> Bson.Null | 1 -> d [ ("p", path ()); ("q", path ()) ] | 2 -> stage "$type" (path ()) | _ -> path () in
  let group = stage "$group" (d (("_id", id) :: ("n", sum (i 1)) :: List.init (Random.int 4) fold)) in
  let before =
    match Random.int 6 with
    | 0 -> [ stage "$set" (d [ ("x", stage "$type" (path ())) ]) ]
    | 1 -> [ stage "$set" (d [ ("x", path ()) ]); stage "$match" (d [ ("x", condition (pick fields)) ]) ]
    | 2 -> [ stage "$project" (d [ ("a", up); ("e", up) ]) ]
    | _ -> []
  in
  let behind = match Random.int 5 with 0 -> [ stage "$match" (d [ ("n", d [ ("$gt", i 3) ]) ]) ] | 1 -> [ stage "$sort" (d [ ("n", down); ("_id", up) ]); stage "$limit" (i 5) ] | _ -> [] in
  (stage "$match" q :: before) @ (if Random.int 5 = 0 then [ stage "$count" (s "n") ] else group :: behind)

let try_ f = match f () with v -> Ok v | exception Refused.Refused (n, _) -> Error n

type asked = { mutable questions : int; mutable of_columns : int; mutable chosen : int }

let none () = { questions = 0; of_columns = 0; chosen = 0 }

let any_case () = Query.Vars.make ~collation:(d [ ("locale", s "en"); ("strength", i 2) ]) []

(* The same is asked of both, with the index named or not. *)
let ask_both ?tx ?(is_named = true) ?(place = "") asked db c plain =
  let q = selector 1 in
  let hint = if is_named && Random.int 3 > 0 then Some "columns" else None and vars = if Random.int 6 = 0 then Some (any_case ()) else None in
  let compare what f =
    let effort = Effort.make () in
    let ours = try_ (fun () -> f ~effort ?hint c) and theirs = try_ (fun () -> f ~effort:(Effort.make ()) ?hint:None plain) in
    let show = function Ok docs -> show_docs docs | Error n -> Printf.sprintf "refused with %d" n in
    let is_same = match (ours, theirs) with Ok a, Ok b -> List.equal Bson.same a b | Error _, Error _ -> true | _ -> false in
    if not is_same then fail (Printf.sprintf "%s: %s\nwith columns:\n%s\nwithout:\n%s\n" place what (show ours) (show theirs));
    asked.questions <- asked.questions + 1;
    if List.exists is_of_columns (Effort.looks effort) then begin
      asked.of_columns <- asked.of_columns + 1;
      if hint = None then asked.chosen <- asked.chosen + 1
    end
  in
  match Random.int 5 with
  | 0 -> compare ("count " ^ Bson.to_string q) (fun ~effort ?hint c -> [ i (Engine.count db ?tx ~effort ?hint ?vars c q) ])
  | 1 -> let name = pick (fields @ others) in compare (Printf.sprintf "%s of %s" name (Bson.to_string q)) (fun ~effort ?hint c -> Engine.distinct db ?tx ~effort ?hint ?vars c name q)
  | _ -> let stages = stages q in compare (Bson.to_string (l stages)) (fun ~effort ?hint c -> Engine.aggregate db ?tx ~effort ?hint ?vars c stages)

(* Many of them, of which most are answered by columns, or none if there [are] none. With few documents, or as many notes, nobody takes them who need not. *)
let same ?tx ?(are = true) ?(are_better = are) what db c plain =
  let asked = none () in
  for _ = 1 to 40 do ask_both ?tx ~is_named:are ~place:what asked db c plain done;
  check (Printf.sprintf "%s: %d of %d by columns, and %d of them by choice" what asked.of_columns asked.questions asked.chosen)
    (if are then asked.of_columns > 20 && (asked.chosen > 0 || not are_better) else asked.of_columns = 0)

let next = ref 0
let new_ones n = List.init n (fun _ -> incr next; document !next)

let change ?tx db cs =
  let both f = List.iter f cs in
  let some () = let at = Random.int (!next + 1) in d [ ("_id", d [ ("$gte", i at); ("$lt", i (at + Random.int 200)) ]) ] in
  match Random.int 8 with
  | 0 | 1 -> let docs = new_ones (pick [ 1; 3; 60; 400 ]) in both (fun c -> ignore (Engine.insert_many db ?tx c docs))
  | 2 -> let q = some () in both (fun c -> ignore (Engine.remove db ?tx c q))
  | 3 -> let q = some () in both (fun c -> ignore (Engine.update db ?tx c ~multi:true ~upsert:false q (d [ ("$unset", d [ ("b", i 1) ]) ])))
  | 4 -> let id = 1 + Random.int !next in let doc = document id in both (fun c -> ignore (Engine.update db ?tx c ~multi:false ~upsert:true (d [ ("_id", i id) ]) doc))
  | _ ->
    let q = some () and name = pick ("x" :: fields) in
    let u = set [ (name, value name) ] in
    (* some have no document at the place *)
    both (fun c -> ignore (try_ (fun () -> Engine.update db ?tx c ~multi:true ~upsert:false (d [ ("$and", l [ q; d [ ("e", d [ ("$not", d [ ("$type", s "number") ]) ]) ]; d [ ("e", d [ ("$not", d [ ("$type", s "array") ]) ]) ] ]) ]) u)))

let%test_unit "the same answers, whatever is written" =
  with_few_notes @@ fun () ->
  let asked = none () in
  List.iter
    (fun seed ->
      Random.init seed;
      next := 0;
      let dir = directory () in
      let session f = with_db ~dir (fun db -> f db (Engine.collection db "t") (Engine.collection db "plain")) in
      session (fun db c plain ->
          let docs = new_ones 1500 in
          List.iter (fun c -> ignore (Engine.insert_many db c (take 700 docs))) [ c; plain ];
          columns db c fields;
          List.iter (fun c -> ignore (Engine.insert_many db c (drop 700 docs))) [ c; plain ]);
      for _ = 1 to 4 do
        session (fun db c plain ->
            for _ = 1 to 25 do
              (match Random.int 4 with
               | 0 ->
                 (* all of it or nothing, and it sees what it has written *)
                 let tx = Engine.begin_txn db in
                 for _ = 1 to 1 + Random.int 3 do change ~tx db [ c; plain ]; ask_both ~tx asked db c plain done;
                 if Random.bool () then Engine.commit_txn db tx else Engine.abort_txn db tx
               | 1 ->
                 let draft = Engine.draft db in
                 let c = Engine.collection draft "t" and plain = Engine.collection draft "plain" in
                 for _ = 1 to 1 + Random.int 3 do change draft [ c; plain ]; ask_both asked draft c plain done;
                 if Random.bool () then Engine.commit_draft draft () else Engine.end_draft draft
               | _ -> change db [ c; plain ]);
              for _ = 1 to 6 do ask_both asked db c plain done
            done;
            is_sound db c)
      done)
    [ 1; 2; 3 ];
  check (Printf.sprintf "%d questions, %d by columns, %d of them by choice" asked.questions asked.of_columns asked.chosen)
    (asked.of_columns > asked.questions / 2 && asked.chosen > asked.questions / 20)

(* ---- whatever becomes of the collection ---------------------------------------------------------------------- *)

(* f db c plain, which have the same documents *)
let with_both ?dir ?(docs = 1200) f =
  Random.init 4;
  next := 0;
  with_db ?dir (fun db ->
      let c = Engine.collection db "t" and plain = Engine.collection db "plain" and docs = new_ones docs in
      List.iter (fun c -> ignore (Engine.insert_many db c docs)) [ c; plain ];
      columns db c fields;
      f db c plain)

let%test_unit "whatever becomes of its collection" =
  with_few_notes @@ fun () ->
  with_both (fun db c plain ->
      let t = Engine.collection db "t" in
      let change_some () = for _ = 1 to 6 do change db [ t; plain ] done in
      let is_so ?are ?are_better what = change_some (); same ?are ?are_better what db t plain; is_sound db t in
      is_so "as it was made";
      Engine.rename_collection db "t" ~into:"u";
      same "with another name" db (Engine.collection db "u") plain;
      Engine.rename_collection db "u" ~into:"t";
      is_so "and with the old one";
      let hidden is = Engine.modify db c (d [ ("index", d [ ("name", s "columns"); ("hidden", Bool is) ]) ]) in
      hidden true;
      refused 2 (fun () -> ignore (Engine.count db ~hint:"columns" c all));
      is_so ~are:false "nobody uses it while it is hidden";
      hidden false;
      is_so "but it is kept up to date";
      List.iter (fun option -> refused 67 (fun () -> Engine.modify db c (d [ ("index", d [ ("name", s "columns"); option ]) ])))
        [ ("unique", Bson.Bool true); ("prepareUnique", Bool true) ];
      Engine.rebuild_indexes db c (fun _ -> true);
      is_so "made anew";
      Engine.drop_index db c ~name:"columns";
      is_so ~are:false "without it";
      columns db c fields;
      is_so "with another one";
      (* a pipeline puts others into its place *)
      List.iter (fun into -> ignore (Engine.aggregate db plain [ stage "$match" (d [ ("a", d [ ("$ne", i 3) ]) ]); stage "$sort" (d [ ("_id", up) ]); stage "$out" (s into) ])) [ "t"; "other" ];
      Engine.rename_collection db ~replace:true "other" ~into:"plain";
      is_so "with the documents of a pipeline";
      (* which leaves only the index of the ids *)
      List.iter (fun c -> Engine.cap db c ~size:60_000) [ c; plain ];
      columns db c fields;
      is_so "with a limit, where the first ones go";
      Engine.drop_collection db "t";
      Engine.drop_collection db "plain";
      columns db c fields;
      let none = Engine.aggregate db ~hint:"columns" c [ stage "$group" (d [ ("_id", s "$a") ]) ] in
      check "one of a collection that has no documents" (none = [] && Engine.count db ~hint:"columns" c (d [ ("a", i 1) ]) = 0);
      is_so ~are_better:false "in which there are some then")

let%test_unit "in a transaction" =
  with_few_notes @@ fun () ->
  with_both (fun db c plain ->
      let others = List.map (Engine.collection db) [ "others"; "others.plain" ] in
      let docs = new_ones 300 in
      let make tx c = Engine.ensure_index db ~tx c ~name:"columns" ~keys:(d [ ("$**", s "columnstore") ]) ~unique:false ~sparse:false ~options:[ ("wildcardProjection", d (List.map (fun name -> (name, up)) fields)) ] in
      let made = List.hd others and beside = List.nth others 1 in
      let attempt end_ =
        let tx = Engine.begin_txn db in
        List.iter (fun c -> ignore (Engine.insert_many db ~tx c docs)) others;
        make tx made;
        same ~tx "one that is made in it" db made beside;
        Engine.drop_index db ~tx c ~name:"columns";
        same ~tx ~are:false "without one that is dropped in it" db c plain;
        end_ db tx
      in
      attempt Engine.abort_txn;
      same "it is there again" db c plain;
      check "and the other is not" (Engine.index_names made = []);
      (* what was noted in one that is dropped then says nothing about whoever gets its table *)
      let tx = Engine.begin_txn db in
      List.iter (fun c -> ignore (Engine.update db ~tx c ~multi:true ~upsert:false all (set [ ("a", i 5) ]))) [ c; plain ];
      Engine.drop_index db ~tx c ~name:"columns";
      Engine.ensure_index db ~tx c ~name:"other" ~keys:(d [ ("x", up) ]) ~unique:false ~sparse:false;
      Engine.commit_txn db tx;
      is_sound db c;
      Engine.drop_index db c ~name:"other";
      columns db c fields;
      attempt (fun db tx -> Engine.commit_txn db tx);
      same "it is there for all" db made beside;
      check "and the other one is gone" (Engine.index_names c = []);
      List.iter (is_sound db) [ c; made ];
      (* and in one beside which others can write *)
      let draft = Engine.draft db in
      let both = List.map (Engine.collection draft) [ "new"; "new.plain" ] in
      List.iter (fun c -> ignore (Engine.insert_many draft c docs)) both;
      columns draft (List.hd both) fields;
      change draft both;
      same "one that is made in a draft" draft (List.hd both) (List.nth both 1);
      Engine.commit_draft draft ();
      let c = Engine.collection db "new" in
      same "it is there when all of it is" db c (Engine.collection db "new.plain");
      is_sound db c)

(* Whoever wants the documents themselves, or not all of them, or wants them as they lie or in an order, gets them from where they are. *)
let%test_unit "what is not asked of it" =
  with_both (fun db c plain ->
      let by_b = stage "$group" (d [ ("_id", s "$b"); ("n", sum (i 1)); ("a", stage "$first" (s "$a")) ]) in
      let the_last = stage "$group" (d [ ("_id", s "$b"); ("all", sum (i 1)); ("it", stage "$last" (s "$$ROOT")) ]) in
      let ask ?sort stages c = let effort = Effort.make () in let docs = Engine.aggregate db ~effort ?sort c stages in (docs, List.exists is_of_columns (Effort.looks effort)) in
      List.iter
        (fun (what, sort, stages, expected) ->
          let ours, by_columns = ask ?sort stages c in
          check_docs what (fst (ask ?sort stages plain)) ours;
          check_eq what ~show:string_of_bool ~expected ~got:by_columns)
        [ ("all of them", None, [ by_b ], true); ("as they lie", Some (d [ ("$natural", down) ]), [ by_b ], false); ("the first ones", None, [ stage "$limit" (i 700); by_b ], false);
          ("in an order", None, [ stage "$sort" (d [ ("c", up); ("_id", up) ]); by_b ], false); ("a field that it does not have", None, [ stage "$group" (d [ ("_id", s "$x") ]) ], false);
          ("the documents", None, [ the_last ], false);
          ("how many", None, [ stage "$match" (d [ ("a", i 3) ]); stage "$count" (s "n") ], true) ];
      let effort = Effort.make () in
      check_docs "the documents, by columns if they are named" (Engine.aggregate db plain [ the_last ]) (Engine.aggregate db ~effort ~hint:"columns" c [ the_last ]);
      is_read "the documents, by columns if they are named" "columns" effort;
      let effort = Effort.make () in
      check "no more than so many" (Engine.count db ~effort ~most:7 c (d [ ("a", d [ ("$gt", i 0) ]) ]) = 7);
      is_read "no more than so many" "" effort;
      let nothing = d [ ("a", d [ ("$in", l []) ]) ] in
      check "to know that nothing matches nobody looks at anything" (looking (fun effort -> Engine.count db ~effort c nothing) = (0, 0, 0));
      check "and with a hint it is the same" (Engine.count db ~hint:"columns" c nothing = 0);
      refused 2 (fun () -> ignore (Engine.aggregate db ~hint:"columns" ~sort:(d [ ("$natural", up) ]) c [ by_b ])))

(* It has all that is asked, but something else takes less. *)
let%test_unit "what takes less without it" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      let doc n = d [ ("_id", i n); ("a", i (n mod 9)); ("c", i (n / 15)); ("e", l [ d [ ("f", i n) ] ]) ] in
      ignore (Engine.insert_many db c (List.init 1200 doc));
      columns db c [ "a"; "c"; "e.f" ];
      index db c [ ("c", up) ];
      let asks ?hint what expected q path =
        let effort = Effort.make () in
        ignore (Engine.aggregate db ~effort ?hint c [ stage "$match" (d q); stage "$group" (d [ ("_id", s "$a"); ("n", sum (s path)) ]) ]);
        is_read what expected effort
      in
      let more = [ ("c", d [ ("$gt", i 3) ]) ] in
      asks "all of them" "columns" [] "$c";
      asks "a few that another index knows" "" [ ("c", i 3) ] "$c";
      asks "more than a few" "columns" more "$c";
      asks "more than a few, by another index that is named" "" ~hint:"c_1" more "$c";
      asks "what only the documents have" "" [] "$e.f";
      asks "what only the documents have, with it named" "columns" ~hint:"columns" [] "$e.f";
      let effort = Effort.make () in
      check "a range is counted" (Engine.count db ~effort c (d more) = 1140);
      is_read "whose entries say how many they are" "" effort;
      let some = !Catalog.some_notes in
      Fun.protect ~finally:(fun () -> Catalog.some_notes := some) (fun () ->
          Catalog.some_notes := 10_000;
          ignore (Engine.update db c ~multi:true ~upsert:false all (d [ ("$inc", d [ ("a", i 1) ]) ]));
          asks "all of them, of which each is noted" "" [] "$c";
          columns db c ~name:"new" [ "a"; "c" ];
          asks "the one of two that has no notes" "new" [] "$c";
          asks "the other one, if it is named" "columns" ~hint:"columns" [] "$c"))

let%test_unit "what is near" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      let place n = d [ ("type", s "Point"); ("coordinates", l [ Bson.Float (float_of_int n /. 1000.); i 0 ]) ] in
      ignore (Engine.insert_many db c (List.init 1200 (fun n -> d ([ ("_id", i n); ("a", i (n mod 3)) ] @ if n mod 2 = 0 then [ ("p", place n) ] else []))));
      index db c [ ("p", s "2dsphere") ];
      let near = d [ ("a", i 0); ("p", d [ ("$near", d [ ("$geometry", place 0); ("$maxDistance", i 10_000) ]) ]) ] in
      let counted what = check_eq what ~show:string_of_int ~expected:15 ~got:(Engine.count db c near) in
      counted "within ten kilometres";
      columns db c [ "_id"; "a"; "p" ];
      counted "also with it";
      index db c [ ("a", up) ];
      List.iter (fun hint -> refused 291 (fun () -> ignore (Engine.count db ~hint c near))) [ "a_1"; "columns" ])

(* Who asks how many documents came to each stage hears it without a look at them, but for the few whose values are too long for a column. *)
let%test_unit "each stage has its documents counted" =
  with_both (fun db c plain ->
      let x = stage "$set" (d [ ("x", d [ ("$add", l [ d [ ("$ifNull", l [ s "$c"; i 0 ]) ]; i 1 ]) ]) ]) in
      let above n = stage "$match" (d [ ("x", d [ ("$gt", i n) ]) ]) and sum_by_b path = stage "$group" (d [ ("_id", s "$b"); ("n", d [ ("$sum", s path) ]) ]) in
      let by_b = sum_by_b "$x" in
      let some = stage "$match" (d [ ("c", d [ ("$type", s "double") ]); ("a", d [ ("$ne", i 3) ]) ]) in
      let come c stages =
        let effort = Effort.make ~stages:true () in
        ignore (Engine.aggregate db ~effort c stages);
        let look = List.hd (Effort.looks effort) in
        (look, look.matched :: List.map snd (Effort.stages effort))
      in
      let made stages = List.length (Engine.aggregate db plain stages) in
      List.iter
        (fun stages ->
          let look, got = come c stages and expected = List.init (List.length stages) (fun n -> made (take (Int.max 1 n) stages)) in
          check_eq (Bson.to_string (l stages)) ~show:(fun l -> String.concat " " (List.map string_of_int l)) ~expected ~got;
          check (Printf.sprintf "by %s, with %d rows and %d documents" (if is_of_columns look then "columns" else "documents") (Effort.keys_of look) look.documents)
            (is_of_columns look && look.documents < 30 && Effort.keys_of look = 1200))
        [ [ some; sum_by_b "$c" ]; [ some; x; by_b; stage "$sort" (d [ ("n", down) ]) ]; [ some; x; above 2; by_b; stage "$match" (d [ ("n", d [ ("$gt", i 40) ]) ]) ];
          [ some; x; above 2; stage "$set" (d [ ("x", d [ ("$multiply", l [ s "$x"; i 2 ]) ]) ]); above 8; by_b ]; [ some; x; above 4; stage "$count" (s "n") ];
          [ some; stage "$group" (d [ ("_id", s "$c"); ("n", sum (i 1)) ]); stage "$match" (d [ ("n", d [ ("$gt", i 20) ]) ]); stage "$sort" (d [ ("_id", up) ]) ] ])

let%test_unit "more notes in one transaction than wait for its end" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      columns db c [ "a" ];
      ignore (Engine.insert_many db c (List.init 30_000 (fun n -> d [ ("_id", i n); ("a", i (n mod 7)); ("b", i n) ])));
      ignore (Engine.update db c ~multi:true ~upsert:false (d [ ("a", i 3) ]) (set [ ("a", s "three") ]));
      let effort = Effort.make () in
      check "each counts as it is" (Engine.count db ~effort c (d [ ("a", s "three") ]) = 4286 && Engine.count db c (d [ ("a", i 3) ]) = 0);
      let look = List.hd (Effort.looks effort) in
      check "and nobody has looked at a document" (is_of_columns look && look.documents = 0 && Effort.keys_of look = 30_000);
      is_sound db c)

(* ---- by whom, and when --------------------------------------------------------------------------------------- *)

let%test_unit "made while others write" =
  with_few_notes @@ fun () ->
  let asked = none () in
  let round seed =
    Random.init seed;
    next := 0;
    let dir = directory () in
    with_db ~dir (fun db ->
        let c = Engine.collection db "t" and plain = Engine.collection db "plain" and docs = new_ones 9000 in
        List.iter (fun c -> ignore (Engine.insert_many db c docs)) [ c; plain ];
        let is_made = ref false and written = ref 0 in
        (* nobody gets an answer from it before it has all, and more is noted meanwhile than may stay so *)
        let write () =
          while not !is_made do
            if !written < 2 then begin
              for _ = 1 to 4 do change db [ c; plain ] done;
              incr written;
              check "it is not made yet" (not !is_made)
            end;
            ask_both ~is_named:false ~place:"while it is made" asked db c plain;
            Eio.Fiber.yield ()
          done
        in
        Eio.Fiber.both (fun () -> columns db c fields; is_made := true) write;
        is_sound db c;
        same "it has them as they are" db c plain);
    are_few "when it is made" ~documents:9000 (notes_in dir "t")
  in
  List.iter round [ 5; 6; 7 ]

let%test_unit "notes do not pile up" =
  with_few_notes @@ fun () ->
  let dir = directory () in
  let session f = with_db ~dir (fun db -> f db (Engine.collection db "t")) in
  session (fun db c ->
      ignore (Engine.insert_many db c (List.init 1200 (fun n -> d [ ("_id", i n); ("e", d [ ("f", i n); ("g", i 0) ]) ])));
      columns db c [ "e.f" ]);
  let update db ?tx c n field = ignore (Engine.update db ?tx c ~multi:true ~upsert:false (d [ ("_id", d [ ("$lt", i n) ]) ]) (set [ (field, i 1) ])) in
  session (fun db c -> update db c 20 "e.g");
  check_eq "a change beside its fields is not noted" ~show:string_of_int ~expected:0 ~got:(notes_in dir "t");
  session (fun db c -> update db c 20 "e.f");
  check_eq "but one of them is" ~show:string_of_int ~expected:19 ~got:(notes_in dir "t");
  (* also if nothing is written there any more in the end *)
  let in_transaction what f =
    session (fun db c ->
        let tx = Engine.begin_txn db in
        f db tx c;
        Engine.commit_txn db tx);
    are_few what ~documents:1200 (notes_in dir "t")
  in
  let insert db tx = ignore (Engine.insert db ~tx (Engine.collection db "other") (d [])) in
  in_transaction "after a transaction" (fun db tx c -> update db ~tx c 500 "e.f"; insert db tx);
  in_transaction "after one that has parts" (fun db tx c -> Engine.part tx (fun tx -> update db ~tx c 900 "e.f"); Engine.part tx (fun tx -> insert db tx))

let%test_unit "a time series has none" =
  with_db (fun db ->
      let c = Engine.collection db "series" in
      Engine.create_collection db c ~kind:(Kind.series "t") ();
      refused 72 (fun () -> columns db c [ "v" ]))

let%test_unit "one whose making was interrupted" =
  let dir = directory () in
  let keep = ref [] in
  with_both ~dir (fun db c _ -> Engine.drop_index db c ~name:"columns"; keep := Engine.find db c all);
  eio (fun _ ->
      let store = Store.open_ ~durability:No_sync dir in
      let { Write.catalog; _ } = Write.open_ ~bell:(Bell.make ()) store in
      let work = Catalog.work catalog (Store.begin_write store) in
      let c = Catalog.collection catalog "t" in
      let spec = Query.Key.spec ~name:"columns" ~options:[ ("wildcardProjection", d (List.map (fun name -> (name, up)) fields)) ] (d [ ("$**", s "columnstore") ]) in
      let index = Catalog.add_index catalog work c spec ~ready:false in
      let records = Option.get (Catalog.table work c) and blocks = Lazy.force (Option.get index.blocks) in
      (* there are blocks, but whoever made them had not come to all documents, *)
      let lying n = let key = Query.Key_codec.encode (i n) in Option.map (fun raw -> (key, Raw.document raw)) (Store.find work.txn records key) in
      let left_out = List.filter_map lying (List.init 90 (fun n -> 2 * n)) in
      List.iter (fun (key, _) -> ignore (Store.del work.txn records key)) left_out;
      check "some are made" (Store.gather work.txn blocks ~documents:records "" && Store.put_blocks work.txn (Catalog.to_write index) blocks);
      List.iter (fun (key, doc) -> Store.put work.txn records key doc) left_out;
      (* and others have been written since *)
      let note doc = Blocks.note blocks (Codec.encode doc) in
      List.iter (fun n -> Catalog.note_document work c index ~id:(Query.Key_codec.encode (i n)) (note (d [ ("a", s "wrong") ]))) [ 3; 4 ];
      ignore (Store.commit work.txn);
      Store.close store);
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      while Engine.index_names c = [] do Eio.Fiber.yield () done;
      check_docs "the documents are what they were" !keep (Engine.find db c all);
      is_sound db c;
      Random.init 6;
      same "it is made when the database is opened again" db c (Engine.collection db "plain"))

let child dir _ = with_db ~dir (fun db -> Random.init 7; next := 5_000; for _ = 1 to 40 do change db (List.map (Engine.collection db) [ "t"; "plain" ]) done)
let spawn = again "columns" child

let%test_unit "others write to it from elsewhere" =
  with_few_notes @@ fun () ->
  let dir = directory () in
  with_both ~dir (fun db c plain ->
      let other = spawn dir "writes" in
      let is_over = Eio_unix.run_in_systhread (fun () -> ended other) in
      check "it ended well" (is_over = WEXITED 0);
      same ~are_better:false "it is found here" db c plain;
      is_sound db c;
      for _ = 1 to 5 do change db [ c; plain ] done;
      same "and what is written here goes with it" db c plain;
      is_sound db c)

(* ---- what is wrong with it ------------------------------------------------------------------------------------- *)

let%test_unit "what is wrong with one is found" =
  let dir = directory () in
  let damage f =
    let store = Store.open_ ~durability:No_sync dir in
    let txn = Store.begin_write store in
    f txn (Store.db txn "documents:1");
    ignore (Store.commit txn);
    Store.close store
  in
  let id n = Query.Key_codec.encode (i n) in
  let is what expected =
    with_db ~dir (fun db ->
        let index = List.hd (Engine.check db (Engine.collection db "t")).indexes in
        check_eq what ~show:(String.concat "; ") ~expected ~got:(string_of_int index.entries :: index.wrong))
  in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      columns db c [ "a" ];
      ignore (Engine.insert_many db c (List.init 5000 (fun n -> d [ ("_id", i n); ("a", i n) ]))));
  is "nothing" [ "5000" ];
  damage (fun txn documents -> ignore (Store.del txn documents (id 7)));
  is "it has one that is gone" [ "5000"; "documents in it that are gone: 1" ];
  damage (fun txn documents -> List.iter (fun n -> Store.put txn documents (id n) (Codec.encode (d [ ("_id", i n); ("a", i 0) ]))) [ 70; 4_000 ]);
  is "and two that are others" [ "5000"; "documents in it that are gone: 1"; "documents that are not in it as they are: 2" ];
  damage (fun txn documents -> List.iter (fun n -> Store.put txn documents (id n) (Codec.encode (d [ ("_id", i n) ]))) [ 5_000; 5_001; 5_002 ]);
  is "and not the last three" [ "5000"; "documents that are not in it: 3"; "documents in it that are gone: 1"; "documents that are not in it as they are: 2" ];
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      Engine.rebuild_indexes db c (fun _ -> true);
      is_sound db c)
