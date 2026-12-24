(* The first documents in an order that no index has are told by the columns of one, and only these are read. They are the same as without it, and come in the same
   order, also where that says nothing about two of them. *)
open Support
open Test_column_way

(* It [is_told] of two that are the same otherwise which one comes first: an index has them in its own order. *)
let order ~is_told =
  let field () = ((if Random.int 8 = 0 then pick others else pick fields), pick [ up; down ]) and by_id = ("_id", pick [ up; down ]) in
  let several = field () :: (match Random.int 5 with 0 -> [ field () ] | 1 -> [ field (); by_id ] | 2 -> [ by_id ] | _ -> []) in
  let is_beside name (its, _) = String.starts_with ~prefix:its name || String.starts_with ~prefix:name its in
  let once l = List.fold_left (fun l (name, dir) -> if List.exists (is_beside name) l then l else l @ [ (name, dir) ]) [] l in
  d (once (several @ if is_told then [ by_id ] else []))

(* The same is asked of both, with the index named or not: the first ones at once, or little by little, and as the first stages of a pipeline. *)
let ask_both ?tx ~is_told asked db c plain =
  let q = selector 1 and sort = order ~is_told in
  let skip = pick [ 0; 0; 3; 60 ] and limit = pick [ 0; 1; 5; 5; 20; 300 ] in
  let hint = if Random.int 3 = 0 then Some "columns" else None and vars = if Random.int 6 = 0 then Some (any_case ()) else None in
  let fields = if Random.int 3 = 0 then Some (d [ (pick [ "x"; "e"; "a" ], up) ]) else None in
  let stages = [ stage "$match" q; stage "$sort" sort ] @ (if skip > 0 then [ stage "$skip" (i skip) ] else []) @ if limit > 0 then [ stage "$limit" (i limit) ] else [] in
  let how, ask =
    match Random.int 5 with
    | 0 -> ("in parts", fun ~effort:_ ?hint c -> to_its_end ?tx (Engine.cursor db ?tx ?hint ?vars ~sort ~skip ~limit ?fields c q) (pick [ 1; 2; 7; 101 ]))
    | 1 -> ("by stages", fun ~effort ?hint c -> Engine.aggregate db ?tx ~effort ?hint ?vars c stages)
    | 2 -> ("as a part", fun ~effort ?hint c -> Engine.aggregate db ?tx ~effort ?hint ?vars c [ List.hd stages; stage "$facet" (d [ ("page", l (List.tl stages)); ("all", l [ stage "$count" (s "n") ]) ]) ])
    | _ -> ("at once", fun ~effort ?hint c -> Engine.find db ?tx ~effort ?hint ?vars ~sort ~skip ~limit ?fields c q)
  in
  let effort = Effort.make () in
  let ours = try_ (fun () -> ask ~effort ?hint c) and theirs = try_ (fun () -> ask ~effort:(Effort.make ()) ?hint:None plain) in
  let show = function Ok docs -> show_docs docs | Error n -> Printf.sprintf "refused with %d" n in
  let is_same = match (ours, theirs) with Ok a, Ok b -> List.equal Bson.same a b | Error a, Error b -> a = b | _ -> false in
  let what = Printf.sprintf "%s%s by %s, %d behind the first %d, %s" (Bson.to_string q) (if vars = None then "" else " in any case") (Bson.to_string sort) limit skip how in
  if not is_same then fail (Printf.sprintf "%s\nwith columns:\n%s\nwithout:\n%s\n" what (show ours) (show theirs));
  asked.questions <- asked.questions + 1;
  let sorts (look : Effort.look) = is_of_columns look && Query.Plan.sorts_entries look.plan in
  if List.exists sorts (Effort.looks effort) then begin
    asked.of_columns <- asked.of_columns + 1;
    if hint = None then asked.chosen <- asked.chosen + 1
  end

let%test_unit "the same ones in the same order, whatever is written" =
  with_few_notes @@ fun () ->
  let asked = none () in
  List.iter
    (fun seed ->
      Random.init seed;
      next := 0;
      with_db (fun db ->
          let c = Engine.collection db "t" and plain = Engine.collection db "plain" in
          let docs = new_ones 1500 in
          List.iter (fun c -> ignore (Engine.insert_many db c docs)) [ c; plain ];
          columns db c fields;
          (* one that has the first field of some orders is begun with, and given up if there is no end *)
          let is_told = seed mod 2 = 0 in
          if is_told then List.iter (fun c -> index db c [ ("c", up) ]) [ c; plain ];
          for _ = 1 to 30 do
            (match Random.int 3 with
             | 0 ->
               let tx = Engine.begin_txn db in
               for _ = 1 to 2 do change ~tx db [ c; plain ]; for _ = 1 to 3 do ask_both ~tx ~is_told asked db c plain done done;
               if Random.bool () then Engine.commit_txn db tx else Engine.abort_txn db tx
             | _ -> change db [ c; plain ]);
            for _ = 1 to 10 do ask_both ~is_told asked db c plain done
          done))
    [ 1; 2; 3; 4 ];
  check (Printf.sprintf "%d questions, %d by columns, %d of them by choice" asked.questions asked.of_columns asked.chosen)
    (asked.of_columns > asked.questions / 4 && asked.chosen > asked.questions / 15)

let is_told_by (look : Effort.look) = match look.plan.scans with [ { source = Entries i; _ } ] -> i.spec.name | _ -> ""

(* so many rows and documents were read for it, by which index *)
let check_read what expected ask =
  let effort = Effort.make () in
  ignore (ask effort);
  let read (look : Effort.look) = (is_told_by look, Effort.keys_of look, look.documents) in
  let show l = String.concat ", " (List.map (fun (name, keys, documents) -> Printf.sprintf "%s: %d rows, %d documents" name keys documents) l) in
  check_eq what ~show ~expected ~got:(List.map read (Effort.looks effort))

let doc n = d [ ("_id", i n); ("a", i (n * 7919 mod 5000)); ("b", i (n mod 9)); ("c", i (n mod 2)); ("x", i n); ("filler", s (String.make 300 'f')) ]

let%test_unit "only the first ones are read" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      ignore (Engine.insert_many db c (List.init 5000 doc));
      columns db c [ "a"; "b" ];
      let find ?hint ?(sort = [ ("a", down) ]) ?skip ?limit ?(q = []) () effort = Engine.find db ~effort ?hint ~sort:(d sort) ?skip ?limit c (d q) in
      let some = [ ("b", i 3) ] in
      check_read "the first ten" [ ("columns", 5000, 10) ] (find ~limit:10 ());
      check_read "of those that match" [ ("columns", 5000, 10) ] (find ~limit:10 ~q:some ());
      check_read "none of those before" [ ("columns", 5000, 10) ] (find ~skip:300 ~limit:10 ~q:some ());
      check_read "by two fields" [ ("columns", 5000, 5) ] (find ~sort:[ ("b", up); ("a", down) ] ~limit:5 ());
      (* they lie in the order of the ids, so nobody has to look for these *)
      List.iter (fun dir -> check_read "by a field and the ids" [ ("columns", 5000, 5) ] (find ~sort:[ ("b", up); ("_id", dir) ] ~limit:5 ())) [ up; down ];
      check_docs "the last ones first" (Engine.find db ~sort:(d [ ("b", up); ("_id", down) ]) ~limit:5 c all) (List.init 5 (fun k -> doc (4995 - (9 * k))));
      check_read "all of a few, if it is named" [ ("columns", 5000, 9) ] (find ~hint:"columns" ~q:[ ("a", d [ ("$gt", i 4990) ]) ] ());
      let lie = [ ("", 0, 5000) ] in
      check_read "all of them, from where they lie" lie (find ());
      check_read "by what the columns do not have" lie (find ~sort:[ ("x", up) ] ~limit:10 ());
      check_read "of those that something else says" lie (find ~q:[ ("c", i 1) ] ~limit:10 ());
      check_read "that as well, if it is named" [ ("columns", 5000, 5010) ] (find ~hint:"columns" ~q:[ ("c", i 1) ] ~limit:10 ());
      check_read "in the order of the ids" [ ("", 0, 10) ] (find ~sort:[ ("_id", up) ] ~limit:10 ());
      check_read "in that as well, if it is named" [ ("columns", 5000, 10) ] (find ~hint:"columns" ~sort:[ ("_id", up) ] ~limit:10 ());
      let some_of = Engine.aggregate db c [ stage "$match" (d some); stage "$sort" (d [ ("a", down) ]); stage "$limit" (i 3) ] in
      check_docs "as the first stages" some_of (Engine.find db ~sort:(d [ ("a", down) ]) ~limit:3 c (d some));
      (* whoever changes the first one *)
      let before, _, _ = Engine.find_and_modify db ~sort:(d [ ("a", down) ]) c all (`Update (set [ ("a", i (-1)) ])) in
      check "is told of the greatest" (Option.bind before (fun doc -> Bson.get doc "a") = Some (i 4999));
      check_ids "which is the least then" [ Bson.to_string (Bson.get (Option.get before) "_id" |> Option.get) ] (Engine.find db ~sort:(d [ ("a", up) ]) ~limit:1 c all);
      (* an index in this order has the first ones, but not if there are none for a long time *)
      index db c [ ("a", up) ];
      check_read "by an index in this order" [ ("a_1", 10, 10) ] (find ~limit:10 ());
      ignore (Engine.update db c ~multi:true ~upsert:false (d [ ("a", d [ ("$lt", i 40) ]) ]) (set [ ("b", i 77) ]));
      let effort = Effort.make () in
      let found = find ~q:[ ("b", i 77) ] ~limit:10 () effort in
      check_eq "the greatest of them" ~show:show_docs ~expected:(List.init 10 (fun k -> i (39 - k)) |> List.map (fun a -> d [ ("a", a) ])) ~got:(List.map (fun doc -> d [ ("a", Option.get (Bson.get doc "a")) ]) found);
      check_eq "found by the columns" ~show:Fun.id ~expected:"columns" ~got:(String.concat ", " (List.map is_told_by (Effort.looks effort)));
      let keys = Effort.keys effort - 5000 and documents = Effort.documents effort - 10 in
      check (Printf.sprintf "after %d entries and %d documents by the index" keys documents) (keys > 300 && keys < 400 && documents <= keys))

(* Where documents lie in the order of their ids nobody has to ask for these. Elsewhere each document says its own, for it is not in the columns. *)
let%test_unit "the ids say which one of two comes first, however they lie" =
  let ask what ?collation ?kind ?vars ?(by = fun n -> i (n mod 4)) ~looked_up ?(by_ids = looked_up) id =
    with_db (fun db ->
        let c = Engine.collection db "t" in
        Engine.create_collection db c ?collation ?kind ();
        let docs = List.init 2000 (fun n -> d [ ("_id", id (n * 7919 mod 2000)); ("b", by n) ]) in
        ignore (Engine.insert_many db c docs);
        columns db c [ "b" ];
        let is_right by =
          let sort = d by and effort = Effort.make () in
          let in_order = Query.Sorter.sort_by (Query.Sorter.compile ?vars sort) Fun.id (List.to_seq docs) in
          check_docs (what ^ ", by " ^ Bson.to_string sort) (take 7 (drop 3 in_order)) (Engine.find db ~effort ~hint:"columns" ?vars ~sort ~skip:3 ~limit:7 c all);
          check_eq (what ^ ", looked up") ~show:string_of_int ~expected:(if List.mem_assoc "b" by then looked_up else by_ids) ~got:(Effort.documents effort)
        in
        List.iter is_right [ [ ("b", up); ("_id", up) ]; [ ("b", down); ("_id", down) ]; [ ("_id", down) ]; [ ("_id", up) ] ])
  in
  let vars = any_case () in
  let text n = s (Printf.sprintf "%c%d" "aAbB".[n mod 4] n) and by n = s (List.nth [ "\u{30000}a"; "\u{30000}A"; "\u{30000}b"; "\u{30000}B" ] (n mod 4)) in
  ask "numbers" ~looked_up:7 (fun n -> i n);
  ask "texts" ~looked_up:7 text;
  ask "in the order of a language" ?collation:vars.collation ~vars ~looked_up:7 text;
  (* C knows no letter behind U+2FFFF, and OCaml asks the documents *)
  ask "by texts that OCaml has to put in the order of a language" ?collation:vars.collation ~vars ~by ~looked_up:2007 ~by_ids:7 text;
  ask "in another order than that of the language" ~vars ~looked_up:2007 text;
  ask "as they came" ~kind:(Kind.capped 1_000_000) ~looked_up:2007 (fun n -> i n);
  ask "too long to lie in their order" ~looked_up:2007 (fun n -> s (String.make 1500 'm' ^ string_of_int n))

(* A cursor that goes on has the keys of those that are left, and nobody reads them before they are asked for. *)
let%test_unit "little by little" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      ignore (Engine.insert_many db c (List.init 5000 doc));
      columns db c [ "a"; "b" ];
      let sort = d [ ("a", up) ] and q = d [ ("b", d [ ("$lt", i 2) ]) ] in
      let expected = Engine.find db ~hint:"columns" ~sort c q in
      check_eq "all of them" ~show:string_of_int ~expected:1112 ~got:(List.length expected);
      let cursor = Engine.cursor db ~hint:"columns" ~sort c q in
      let next n =
        let effort = Effort.make () in
        let some = Engine.next ~effort cursor n in
        check_eq "read as they are asked for" ~show:string_of_int ~expected:n ~got:(Effort.documents effort);
        some
      in
      let first = List.concat_map next [ 100; 50 ] in
      (* who is gone does not come, and who comes later is not there *)
      let gone = List.nth expected 500 in
      ignore (Engine.remove db c (d [ ("_id", Option.get (Bson.get gone "_id")) ]));
      ignore (Engine.insert db c (d [ ("_id", i 9999); ("a", i 2500); ("b", i 0) ]));
      let rest = to_its_end cursor 257 in
      check_docs "in parts" (List.filter (fun doc -> not (Bson.same doc gone)) expected) (first @ rest))

(* Of the first ones few are looked up at once, and then more and more, but however many there are, all of them come. *)
let%test_unit "as many as there are" =
  with_db (fun db ->
      let c = Engine.collection db "t" and many = 20_000 in
      ignore (Engine.insert_many db c (List.init many (fun n -> d [ ("_id", i n); ("a", i (n * 7919 mod many)) ])));
      columns db c [ "a" ];
      let sort = d [ ("a", up) ] in
      let are_all what found =
        check_eq what ~show:string_of_int ~expected:many ~got:(List.length found);
        check (what ^ ", in their order") (List.for_all2 (fun a doc -> Bson.get doc "a" = Some (i a)) (List.init many Fun.id) found)
      in
      are_all "at once" (Engine.find db ~hint:"columns" ~sort c all);
      are_all "little by little" (to_its_end ~most:many (Engine.cursor db ~hint:"columns" ~sort c all) 3000))

(* Nobody but an index of places knows how near something is, whatever the columns have of it. *)
let%test_unit "what is near, in an order that the columns have" =
  with_db (fun db ->
      let c = Engine.collection db "t" and plain = Engine.collection db "plain" in
      let docs = List.init 3000 (fun n -> d [ ("_id", i n); ("a", i (n * 7919 mod 97)); ("p", l [ Bson.float (float_of_int (n mod 60) /. 10.); Bson.float (float_of_int (n / 60) /. 10.) ]) ]) in
      List.iter (fun c -> ignore (Engine.insert_many db c docs); index db c [ ("p", s "2dsphere") ]) [ c; plain ];
      columns db c [ "a"; "p" ];
      let near meters = d [ ("p", d [ ("$nearSphere", l [ i 3; i 2 ]); ("$maxDistance", Bson.float (meters /. 6378100.)) ]) ] in
      let is_same q sort =
        let find c = Engine.find db ~sort:(d sort) ~limit:9 c (d q) in
        check_docs (Bson.to_string (d q)) (find plain) (find c)
      in
      List.iter
        (fun sort ->
          is_same (Bson.fields (near 30_000.)) sort;
          is_same (("a", d [ ("$lt", i 50) ]) :: Bson.fields (near 400_000.)) sort)
        [ [ ("a", up); ("_id", up) ]; [ ("a", down); ("_id", up) ]; [ ("_id", down) ] ])

let%test_unit "what is refused" =
  let arrays = [ d [ ("_id", i 1); ("a", l [ i 1; i 2 ]); ("b", l [ i 3 ]) ]; d [ ("_id", i 2); ("a", i 5); ("b", i 1) ] ] in
  with_db ~query_limit:1000 (fun db ->
      let c = Engine.collection db "t" in
      ignore (Engine.insert_many db c (List.init 2000 (fun n -> d [ ("_id", i (n + 10)); ("a", i n); ("b", i 0) ])));
      columns db c [ "a"; "b" ];
      let by_both = d [ ("b", up); ("a", up) ] in
      let find limit = Engine.find db ~hint:"columns" ~sort:by_both ~limit c all in
      check "as many as there may be" (List.length (find 1000) = 1000);
      refused 292 (fun () -> find 1001);
      refused 292 (fun () -> find 0);
      ignore (Engine.insert_many db c arrays);
      refused 2 (fun () -> find 5);
      (* also behind the ids, where nobody has to look at it for the order *)
      List.iter (fun hint -> refused 2 (fun () -> Engine.find db ~hint ~sort:(d [ ("a", up); ("_id", up); ("b", up) ]) ~limit:5 c all)) [ "columns"; "_id_" ];
      check "but not if it is not among those that match" (ids (Engine.find db ~hint:"columns" ~sort:by_both ~limit:5 c (d [ ("a", i 5); ("_id", i 2) ])) = [ "2" ]))
