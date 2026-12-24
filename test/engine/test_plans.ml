(* Which index a query takes, and how little it reads. That the answers are right is for the random tests. *)
open Support

let stage ?sort ?limit db c q =
  let e = Engine.explain db ?sort ?limit c (d q) in
  let name (e : Bson.t) = match Bson.get_string e "indexName" with Some n -> n | None -> Option.get (Bson.get_string e "stage") in
  let back (e : Bson.t) = if Bson.get_string e "direction" = Some "backward" then " back" else "" in
  match Bson.get_list e "inputStages" with Some l -> "OR " ^ String.concat " " (List.map name l) | None -> name e ^ back e

let docs = List.init 1000 (fun n -> d [ ("_id", i n); ("a", i (n mod 10)); ("b", i (n mod 100)); ("c", i n); ("t", l [ i n; i (n + 1) ]) ])
let gt n = d [ ("$gt", i n) ]

let%test_unit "the choice" =
  with_docs docs (fun db c ->
      let is ?sort ?limit q expected = check_eq (Bson.to_string (d q)) ~show:Fun.id ~expected ~got:(stage ?sort:(Option.map d sort) ?limit db c q) in
      is [ ("a", i 1) ] "COLLSCAN";
      index db c [ ("a", up) ];
      index db c [ ("a", up); ("c", down) ];
      index db c [ ("b", up) ];
      index db c [ ("t", up) ];
      index ~sparse:true db c [ ("s", up) ];
      index ~unique:true db c [ ("c", up) ];
      is [] "COLLSCAN";
      is [ ("_id", i 1) ] "IDHACK";
      is [ ("_id", d [ ("$in", l [ i 1; i 2 ]) ]) ] "IDHACK";
      is [ ("_id", gt 5); ("a", i 1) ] "a_1";
      is [ ("a", i 1) ] "a_1";
      is [ ("a", i 1); ("b", i 11) ] "b_1";
      is [ ("a", i 1); ("c", gt 900) ] "a_1_c_-1";
      is [ ("a", i 1); ("c", i 11) ] "c_1";
      is [ ("t", i 7) ] "t_1";
      is [ ("s", Null) ] "COLLSCAN";
      is [ ("s", i 1) ] "s_1";
      is [ ("$or", l [ d [ ("b", i 1) ]; d [ ("c", i 2) ] ]) ] "OR b_1 c_1";
      is [ ("$or", l [ d [ ("b", i 1) ]; d [ ("x", i 2) ] ]) ] "COLLSCAN";
      is ~sort:[ ("c", up) ] [] "c_1";
      is ~sort:[ ("c", down) ] [] "c_1 back";
      is ~sort:[ ("c", up) ] [ ("a", i 1) ] ~limit:5 "a_1_c_-1 back";
      is ~sort:[ ("c", down) ] ~limit:5 [ ("a", d [ ("$in", l [ i 1; i 2; i 3 ]) ]) ] "a_1_c_-1";
      is ~sort:[ ("_id", down) ] ~limit:5 [] "COLLSCAN back")

let%test_unit "what an expression compares with a constant" =
  with_docs docs (fun db c ->
      index db c [ ("c", up) ];
      index db c [ ("t", up) ];
      index db c [ ("a", up); ("b", up) ];
      index ~sparse:true db c [ ("s", up) ];
      index ~partial:(d [ ("c", d [ ("$gte", i 900) ]) ]) db c [ ("b", up) ];
      let is e expected = check_eq (Bson.to_string (d e)) ~show:Fun.id ~expected ~got:(stage db c [ ("$expr", d e) ]) in
      let c_is sign v = [ (sign, l [ s "$c"; v ]) ] in
      is (c_is "$eq" (i 5)) "c_1";
      is [ ("$eq", l [ i 5; s "$c" ]) ] "c_1";
      is [ ("$eq", l [ s "$_id"; i 5 ]) ] "IDHACK";
      is (c_is "$lt" (i 5)) "c_1";
      is (c_is "$gte" (d [ ("$subtract", l [ i 1000; i 5 ]) ])) "c_1";
      is (c_is "$gt" (d [ ("$dateSubtract", d [ ("startDate", s "$$NOW"); ("unit", s "day"); ("amount", i 1) ]) ])) "c_1";
      is (c_is "$in" (l [ i 1; i 2 ])) "c_1";
      is [ ("$and", l [ d (c_is "$gt" (i 5)); d (c_is "$lt" (i 9)); s "$b" ]) ] "c_1";
      is [ ("$or", l [ d (c_is "$eq" (i 5)); d [ ("$eq", l [ s "$a"; i 3 ]) ] ]) ] "OR c_1 a_1_b_1";
      is [ ("$or", l [ d (c_is "$eq" (i 5)); s "$b" ]) ] "COLLSCAN";
      is (c_is "$ne" (i 5)) "COLLSCAN";
      is (c_is "$eq" (s "$b")) "COLLSCAN";
      (* there an array is one value, and the index has those that are in it *)
      is [ ("$eq", l [ s "$t"; i 5 ]) ] "t_1";
      is [ ("$gt", l [ s "$t"; i 995 ]) ] "COLLSCAN";
      (* what is not there comes before everything *)
      is [ ("$gt", l [ s "$s"; i 5 ]) ] "s_1";
      is [ ("$lt", l [ s "$s"; i 5 ]) ] "COLLSCAN";
      (* and so a comparison does not say that a number is there *)
      is [ ("$and", l [ d [ ("$eq", l [ s "$b"; i 7 ]) ]; d (c_is "$gte" (i 900)) ]) ] "c_1";
      is [ ("$and", l [ d [ ("$eq", l [ s "$b"; i 7 ]) ]; d (c_is "$in" (l (List.init 100 (fun n -> i (900 + n))))) ]) ] "b_1_partial")

let%test_unit "nearly everything can be behind the last value that is not wanted" =
  let name n = s (Printf.sprintf "shop %04d" n) and but values = d [ ("$nin", l values) ] in
  let shops =
    List.init 3000 (fun n -> d [ ("_id", i n); ("name", name n); ("open", Bson.Bool (n mod 2 = 0)); ("town", i (n mod 50)); ("kind", i (n mod 30)); ("size", i (n mod 3)) ])
  in
  with_docs shops (fun db c ->
      index db c [ ("kind", up) ];
      index db c [ ("size", up) ];
      let both_there keys q expected =
        index db c keys;
        check_eq (Bson.to_string (d q)) ~show:Fun.id ~expected ~got:(stage db c q)
      in
      let others = but (List.init 50 name) in
      both_there [ ("name", up) ] [ ("name", others); ("kind", i 7) ] "kind_1";
      both_there [ ("name", down) ] [ ("name", others); ("kind", i 7) ] "kind_1";
      both_there [ ("open", up); ("name", up) ] [ ("open", d [ ("$in", l [ Bool true; Bool false ]) ]); ("name", others); ("kind", i 7) ] "kind_1";
      both_there [ ("town", up) ] [ ("town", but (List.init 45 i)); ("size", i 1) ] "town_1")

let%test_unit "whole scans are told of" =
  with_docs docs (fun db c ->
      index db c [ ("a", up) ];
      let told = ref [] in
      let before = !Engine.on_scan in
      Engine.on_scan := (fun name ~selector -> told := (name, selector) :: !told);
      Fun.protect ~finally:(fun () -> Engine.on_scan := before) (fun () ->
          ignore (Engine.find db c all);
          ignore (Engine.count db c (d [ ("a", i 1) ]));
          ignore (Engine.find db c (d [ ("b", i 1) ])));
      check "the last one" (!told = [ ("t", d [ ("b", i 1) ]) ]))

let%test_unit "a page of a feed reads a page" =
  with_docs docs (fun db c ->
      index db c [ ("a", up); ("c", down) ];
      let page q = ignore (Engine.find db c ~sort:(d [ ("c", down) ]) ~limit:10 (d q)) in
      let words f = f (); let before = Gc.minor_words () in f (); Gc.minor_words () -. before in
      let whole = words (fun () -> ignore (Engine.find db c all)) in
      check "of one" (words (fun () -> page [ ("a", i 3) ]) < whole /. 20.);
      check "of three, merged" (words (fun () -> page [ ("a", d [ ("$in", l [ i 1; i 2; i 3 ]) ]) ]) < whole /. 10.))

let%test_unit "the next page of a list begins where the last one ended" =
  let docs = List.init 6000 (fun n -> d [ ("_id", i n); ("a", i (n mod 3)); ("b", i (n * 13 mod 2003)); ("c", i (n mod 7)) ]) in
  with_docs docs (fun db c ->
      index db c [ ("a", up); ("b", down); ("_id", down) ];
      index db c [ ("b", down); ("_id", down) ];
      let less name n = (name, d [ ("$lt", i n) ]) and sort = d [ ("b", down); ("_id", down) ] in
      let is what beside ~by =
        let q = beside @ [ ("$or", l [ d [ less "b" 1000 ]; d [ ("b", i 1000); less "_id" 4000 ] ]) ] in
        check_docs what (List.filteri (fun n _ -> n < 20) (Engine.find db ~sort c (d q))) (Engine.find db ~sort ~limit:20 c (d q));
        check_eq what ~show:Fun.id ~expected:by ~got:(stage ~sort ~limit:20 db c q)
      in
      let by_b = "b_-1__id_-1" and by_a = "a_1_b_-1__id_-1" in
      is "of all" [] ~by:by_b;
      is "of one" [ ("a", i 1) ] ~by:by_a;
      is "of two" [ ("a", d [ ("$in", l [ i 0; i 2 ]) ]) ] ~by:by_a;
      is "of some" [ ("c", d [ ("$ne", i 3) ]) ] ~by:by_b)

(* Down by the first fields and up by the others: from one value to the next the index is read backwards, and in each of them forwards. *)
let%test_unit "an order can turn behind a field" =
  let n = 6000 in
  let docs =
    List.init n (fun k ->
        d [ ("_id", i k); ("at", i (k * 7 mod n)); ("day", i (k * 7 mod n / 25)); ("room", i (k mod 6)); ("stars", i (k mod 5)); ("tags", l [ i (k mod 5); i (k mod 7) ]) ])
  in
  with_docs docs (fun db c ->
      List.iter (index db c)
        [ [ ("at", up) ]; [ ("day", down) ]; [ ("room", up); ("day", up); ("at", up) ]; [ ("stars", up) ]; [ ("stars", up); ("at", down) ]; [ ("tags", up) ]; [ ("tags", up); ("day", up) ] ];
      let is ?hint q sort ~by ~most =
        let q = d q and sort = d sort in
        let what = Printf.sprintf "%s sort %s" (Bson.to_string q) (Bson.to_string sort) in
        let all = expected ~sort docs (Bson.fields q) in
        let page skip =
          let found, read, looked_at = looking (fun effort -> Engine.find db ~effort ?hint ~sort ~skip ~limit:20 c q) in
          check_docs what (take 20 (drop skip all)) found;
          check (Printf.sprintf "%s: %d entries and %d documents" what read looked_at) (read <= most + skip && looked_at <= 20)
        in
        page 0;
        page 30;
        if hint = None then check_eq what ~show:Fun.id ~expected:by ~got:(stage ~sort ~limit:20 db c (Bson.fields q));
        check_docs (what ^ ", in parts") all (to_its_end (Engine.cursor db ?hint c ~sort q) 700)
      in
      let id way = ("_id", way) in
      is [] [ ("at", down); id up ] ~by:"at_1 back" ~most:60;
      is [] [ ("day", down); id down ] ~by:"day_-1" ~most:80;
      is [] [ ("day", up); id up ] ~by:"day_-1 back" ~most:80;
      is [ ("day", d [ ("$lt", i 100) ]) ] [ ("day", down); id up ] ~by:"day_-1" ~most:80;
      is [ ("room", i 3) ] [ ("day", down); ("at", up) ] ~by:"room_1_day_1_at_1 back" ~most:80;
      is [ ("room", i 3); ("day", d [ ("$lt", i 100) ]) ] [ ("day", down); ("at", up); id up ] ~by:"room_1_day_1_at_1 back" ~most:80;
      is [ ("room", d [ ("$in", l [ i 1; i 4 ]) ]) ] [ ("day", up); ("at", down) ] ~by:"room_1_day_1_at_1" ~most:160;
      (* a fifth of them have the same value *)
      is [] [ ("stars", down); id up ] ~hint:"stars_1" ~by:"stars_1 back" ~most:160;
      is [] [ ("stars", down); id down ] ~by:"stars_1 back" ~most:60;
      is [] [ ("stars", down); ("at", up) ] ~hint:"stars_1_at_-1" ~by:"stars_1_at_-1 back" ~most:60;
      is [] [ ("stars", up); ("at", up) ] ~by:"stars_1_at_-1" ~most:160;
      is [ ("tags", i 3) ] [ ("day", down); id up ] ~by:"tags_1_day_1 back" ~most:80)

let%test_unit "what an index says of its later fields can be true of all" =
  let docs = List.init 6000 (fun n -> d [ ("_id", i n); ("a", i (n * 7 mod 6000)); ("b", i 1); ("c", i 1); ("e", i (n * 11 mod 6000)) ]) in
  with_docs docs (fun db c ->
      index db c [ ("a", up); ("b", up); ("c", up) ];
      index db c [ ("e", up) ];
      let least = d [ ("$gte", i 0) ] and below n = d [ ("$lt", i n) ] in
      let is what q expected = check_eq what ~show:Fun.id ~expected ~got:(stage ~sort:(d [ ("e", up) ]) ~limit:10 db c q) in
      is "one in ten matches, and ten are found soon" [ ("a", below 600); ("b", least); ("c", least) ] "e_1";
      is "one in a hundred, and they are not" [ ("a", below 60); ("b", least); ("c", least) ] "a_1_b_1_c_1")

let%test_unit "an $or inside of an $or is in order, too" =
  with_docs docs (fun db c ->
      index db c [ ("a", up); ("c", up) ];
      let either l' = ("$or", l l') and least = ("b", d [ ("$gte", i 0) ]) and most = ("b", d [ ("$lte", i 99) ]) in
      let same = d [ least; either [ d [ ("a", i 5); ("c", gt 900) ]; d [ ("a", i 5); ("c", d [ ("$lt", i 100) ]) ] ] ] in
      let others = d [ most; either [ d [ ("a", gt 8) ]; d [ ("a", d [ ("$lt", i 1) ]) ] ] ] in
      let found = Engine.find db c ~sort:(d [ ("a", down); ("c", down) ]) ~limit:3 (d [ either [ same; others ] ]) in
      check_ids "the greatest first" [ "999"; "989"; "979" ] found)

let%test_unit "who asks only how many there are" =
  with_docs docs (fun db c ->
      index db c [ ("a", up) ];
      let stage name v = d [ (name, v) ] in
      let is what expected stages = check_docs what expected (Engine.aggregate db c stages) in
      let some = stage "$match" (d [ ("a", i 3) ]) and others = stage "$match" (d [ ("a", i 3); ("b", gt 50) ]) in
      let group id each = stage "$group" (d [ ("_id", id); ("n", d [ ("$sum", i each) ]) ]) and count = stage "$count" (s "n") in
      let n id v = d [ ("_id", id); ("n", i v) ] in
      is "of all" [ n Null 1000 ] [ group Null 1 ];
      is "as a driver asks" [ n (i 1) 100 ] [ some; group (i 1) 1 ];
      is "of what the index does not know" [ n (i 1) 50 ] [ others; group (i 1) 1 ];
      is "a page of them" [ n (i 1) 30 ] [ some; stage "$skip" (i 20); stage "$limit" (i 30); group (i 1) 1 ];
      is "the last page" [ n (i 1) 10 ] [ some; stage "$skip" (i 90); stage "$limit" (i 30); group (i 1) 1 ];
      is "sorted before" [ n (i 1) 5 ] [ others; stage "$sort" (d [ ("c", up) ]); stage "$limit" (i 5); group (i 1) 1 ];
      is "behind the last one" [] [ some; stage "$skip" (i 100); group (i 1) 1 ];
      is "of nothing" [] [ stage "$match" (d [ ("a", i 77) ]); count ];
      is "two for each, and more stages" [ d [ ("n", i 200) ] ] [ some; group Null 2; stage "$project" (d [ ("_id", i 0) ]) ];
      is "by its name" [ d [ ("n", i 100) ] ] [ some; count ])

let%test_unit "what is looked for can be longer than any key" =
  let long n rest = s (String.make n 'm' ^ rest) in
  let docs = List.init 20 (fun n -> d [ ("_id", i n); ("a", long (1363 + n) ""); ("b", i (n * 7 mod 20)) ]) in
  with_docs docs (fun db c ->
      index db c [ ("a", up); ("b", up) ];
      let find values = Engine.find db c ~sort:(d [ ("b", up) ]) ~limit:5 (d [ ("a", d [ ("$in", l values) ]) ]) in
      check_ids "nothing begins alike and matches" [] (find [ long 2000 "x"; long 2000 "y"; long 1390 "z" ]);
      check_ids "what does" [ "3"; "19" ] (find [ long 2000 "x"; long 1382 ""; long 1366 "" ]);
      ignore (Engine.insert db c (d [ ("_id", i 100); ("a", long 2000 "x") ]));
      check_ids "each once" [ "100"; "3" ] (find [ long 2000 "x"; long 2000 "y"; long 1366 "" ]))

let in_parts cursor size =
  let rec go parts = if Engine.at_end cursor then List.rev parts else go (Engine.next cursor size :: parts) in
  go []

let%test_unit "a result in parts is the result" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      List.iter (fun n -> ignore (Engine.insert db c (d [ ("_id", if n mod 3 = 0 then s (string_of_int n) else i n); ("n", i (n * 7 mod 50)); ("tags", l [ i n; i (n + 1) ]) ]))) (List.init 200 Fun.id);
      index db c [ ("n", up) ];
      index db c [ ("tags", up) ];
      let same what ?sort ?skip ?limit selector =
        let expected = Engine.find db ?sort ?skip ?limit c selector in
        List.iter
          (fun size ->
            let parts = in_parts (Engine.cursor db ?sort ?skip ?limit c selector) size in
            check "no part is too large" (List.for_all (fun p -> List.length p <= size) parts);
            check_docs (Printf.sprintf "%s, %d at a time" what size) expected (List.concat parts))
          [ 1; 7; 100; 200; 1000 ]
      in
      same "all" all;
      same "backwards" ~sort:(d [ ("_id", down) ]) all;
      same "some of all" (d [ ("n", d [ ("$mod", l [ i 5; i 1 ]) ]) ]);
      same "a range of ids" (d [ ("_id", d [ ("$gt", i 20); ("$lte", i 121) ]) ]);
      same "a range of ids backwards" ~sort:(d [ ("_id", down) ]) (d [ ("_id", d [ ("$gt", i 20); ("$lte", i 121) ]) ]);
      same "ids" (d [ ("_id", d [ ("$in", l [ i 1; i 2; i 4; i 5 ]) ]) ]);
      same "by an index" (d [ ("n", d [ ("$lt", i 20) ]) ]);
      same "by an index of arrays" (d [ ("tags", d [ ("$gt", i 100) ]) ]);
      same "sorted" ~sort:(d [ ("n", down); ("_id", up) ]) all;
      same "within limits" ~skip:13 ~limit:44 all;
      same "nothing" (d [ ("n", i 1000) ]);
      let bytes = Engine.cursor db c all in
      let first = Engine.next_encoded bytes ~docs:100 ~bytes:150 in
      check "bytes count, too" (List.length first < 5 && first <> []);
      check_eq "one is always given" ~expected:1 ~got:(List.length (Engine.next_encoded bytes ~docs:100 ~bytes:1)))

let%test_unit "between two parts others can write" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      List.iter (fun n -> ignore (Engine.insert db c (d [ ("_id", i n); ("n", i n) ]))) (List.init 10 Fun.id);
      index db c [ ("n", up) ];
      let lying = Engine.cursor db c all and listed = Engine.cursor db ~sort:(d [ ("n", up) ]) c (d [ ("n", d [ ("$gte", i 0) ]) ]) in
      let start = ids (Engine.next lying 3) @ ids (Engine.next listed 3) in
      check_eq "the first" ~show:(String.concat ",") ~expected:[ "0"; "1"; "2"; "0"; "1"; "2" ] ~got:start;
      ignore (Engine.remove db c (d [ ("_id", d [ ("$in", l [ i 2; i 4; i 9 ]) ]) ]));
      ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i 5) ]) (set [ ("n", i (-1)) ]));
      Engine.drop_index db c ~name:"n_1";
      check_ids "without what is gone" [ "3"; "5"; "6"; "7"; "8" ] (List.concat (in_parts lying 2));
      check_ids "or does not match any more" [ "3"; "6"; "7"; "8" ] (List.concat (in_parts listed 2));
      let c' = Engine.cursor db c all in
      ignore (Engine.next c' 1);
      Engine.drop_collection db "t";
      refused 175 (fun () -> Engine.next c' 1))

let%test_unit "what chance has chosen once is chosen" =
  with_db (fun db ->
      let c = Engine.collection db "t" and many = 2000 in
      let fill () = ignore (Engine.insert_many db c (List.init many (fun n -> d [ ("_id", i n); ("n", i 1); ("m", i (n * 7 mod many)); ("tags", l [ i n; i (n + 1) ]) ]))) in
      index db c [ ("n", up); ("m", up) ];
      index db c [ ("tags", up) ];
      let half what n = if n < many * 4 / 10 || n > many * 6 / 10 then failwith (Printf.sprintf "%s: %d of %d" what n many) in
      let expr e = [ ("$expr", e) ] and from path least = d [ ("$gte", l [ s path; i least ]) ] and drawn = d [ ("$lt", l [ d [ ("$rand", d []) ]; Bson.float 0.5 ]) ] in
      let n_is v = ("n", i v) and by_tags = d [ ("tags", up) ] in
      let ways =
        [ ("$sampleRate", [ n_is 1; ("$sampleRate", Bson.float 0.5) ]);
          ("in an $and", [ ("$and", l [ d [ ("$and", l [ d [ n_is 1 ] ]) ]; d [ ("$sampleRate", Bson.float 0.5) ] ]) ]);
          ("beside an $expr", [ ("$and", l [ d (expr (from "$n" 1)); d (expr drawn) ]) ]);
          ("inside of an $expr", expr (d [ ("$and", l [ drawn; from "$n" 1 ]) ])) ]
      in
      List.iter
        (fun (what, asked) ->
          let half way n = half (what ^ ", " ^ way) n and with_tags = d (("tags", d [ ("$gte", i 0) ]) :: asked) and asked = d asked in
          let all_of cursor = List.length (List.concat (in_parts cursor 100)) in
          fill ();
          half "as they lie" (all_of (Engine.cursor db c asked));
          half "sorted" (all_of (Engine.cursor db ~sort:by_tags c asked));
          half "by an index of arrays" (all_of (Engine.cursor db ~hint:"tags_1" c with_tags));
          half "sorted by what an index has" (all_of (Engine.cursor db ~hint:"n_1_m_1" ~sort:(d [ ("m", up) ]) c asked));
          half "in a pipeline" (List.length (Engine.aggregate db c [ d [ ("$match", asked) ]; d [ ("$sort", by_tags) ] ]));
          half "changed" (Engine.update db c ~multi:true ~upsert:false ~hint:"tags_1" with_tags (set [ ("changed", Bool true) ])).matched;
          half "removed" (Engine.remove db c ~hint:"tags_1" with_tags);
          (* what else is asked is asked again *)
          let listed = Engine.cursor db ~sort:by_tags c asked in
          ignore (Engine.next listed 1);
          ignore (Engine.update db c ~multi:true ~upsert:false all (set [ n_is (-1) ]));
          check_ids what [] (List.concat (in_parts listed 100));
          ignore (Engine.remove db c all))
        ways)

(* Whatever others do between two parts, a document that nobody touches comes once, in its place. *)
let%test_unit "in the order of an index, between two parts others can write" =
  Random.init 7;
  let calm = 150 in
  let round what ~sort ~selector disturb =
    with_db (fun db ->
        let c = Engine.collection db "t" in
        ignore (Engine.insert_many db c (List.init calm (fun n -> d [ ("_id", i n); ("n", i (n * 7 mod 50)); ("m", i n) ])));
        index db c [ ("n", up); ("m", down) ];
        let cursor = Engine.cursor db c ~sort selector in
        let expected = Engine.find db c ~sort selector in
        let rec go parts turn =
          if Engine.at_end cursor then List.concat (List.rev parts)
          else begin
            let part = Engine.next cursor (1 + Random.int 20) in
            disturb db c turn;
            go (part :: parts) (turn + 1)
          end
        in
        let is_calm doc = match Bson.get_int doc "_id" with Some id -> id < calm | None -> false in
        check_docs what expected (List.filter is_calm (go [] 1)))
  in
  let restless db c n =
    for _ = 1 to 10 do
      let id = calm + Random.int 40 in
      match Random.int 3 with
      | 0 -> ignore (Engine.remove db c (d [ ("_id", i id) ]))
      | _ -> ignore (Engine.update db c ~multi:false ~upsert:true (d [ ("_id", i id) ]) (set [ ("n", n ()); ("m", i id) ]))
    done
  in
  let one () = i (Random.int 50) in
  let several () = if Random.bool () then one () else l [ one (); one () ] in
  List.iter
    (fun (order, sort) ->
      List.iter
        (fun (some, selector) ->
          let round what = round (Printf.sprintf "%s, %s, %s" order some what) ~sort ~selector in
          round "others write" (fun db c _ -> restless db c one);
          round "arrays come" (fun db c turn -> restless db c (if turn < 3 then one else several));
          round "the index goes" (fun db c turn -> restless db c one; if turn = 2 then Engine.drop_index db c ~name:"n_1_m_-1");
          round "another comes" (fun db c turn ->
              if turn = 2 then begin Engine.drop_index db c ~name:"n_1_m_-1"; index db c [ ("n", up); ("m", down) ] end))
        [ ("all", all); ("some", d [ ("n", d [ ("$gte", i 5); ("$lt", i 45) ]) ]) ])
    [ ("forwards", d [ ("n", up); ("m", down) ]); ("backwards", d [ ("n", down); ("m", up) ]); ("both up", d [ ("n", up); ("m", up) ]); ("both down", d [ ("n", down); ("m", down) ]) ]

(* A document has several entries there, of which such a query reads one. *)
let%test_unit "in the order of an index with arrays, each document comes once" =
  let with_tags n = d [ ("_id", i n); ("tags", l [ s "a"; s (Printf.sprintf "b%d" (n mod 3)); s "c" ]); ("state", i (n mod 2)); ("n", i (n * 7 mod 50)) ] in
  let nothing _ _ _ _ = () and the_index_goes _ name db c = Engine.drop_index db c ~name in
  let another_has_its_name keys name db c =
    Engine.drop_index db c ~name;
    Engine.ensure_index db c ~name ~keys:(d keys) ~unique:false ~sparse:false ~partial:(d [ ("n", i 3) ])
  in
  let more_arrays _ _ db c = ignore (Engine.insert db c (d [ ("_id", i 1000); ("tags", s "z"); ("state", l [ i 5; i 6 ]); ("n", i 1) ])) in
  List.iter
    (fun (keys, name) ->
      List.iter
        (fun (what, disturb) ->
          List.iter
            (fun (sort, selector) ->
              with_docs (List.init 100 with_tags) (fun db c ->
                  index db c keys;
                  let expected = Engine.find db c ~sort selector in
                  check_docs (Printf.sprintf "%s, %s: %s by %s" name what (Bson.to_string selector) (Bson.to_string sort)) expected
                    (to_its_end ~most:101 ~between:(fun turn -> if turn = 2 then disturb keys name db c) (Engine.cursor db c ~sort selector) 7)))
            [ (all, d [ ("tags", s "a"); ("state", i 1) ]); (all, d [ ("tags", s "b1") ]); (all, d [ ("tags", s "c"); ("n", d [ ("$gte", i 3) ]) ]);
              (d [ ("state", up); ("n", up) ], d [ ("tags", s "a") ]); (d [ ("state", down); ("n", down) ], d [ ("tags", s "b0") ]) ])
        [ ("undisturbed", nothing); ("the index goes", the_index_goes); ("another has its name", another_has_its_name); ("another field gets arrays", more_arrays) ])
    [ ([ ("tags", up); ("state", up); ("n", up) ], "tags_1_state_1_n_1"); ([ ("tags", down); ("state", down); ("n", down) ], "tags_-1_state_-1_n_-1") ]

(* The entries of the others are between those that are read: they are passed by, and are no place to go on from. *)
let%test_unit "in parts by an index that has its array behind another field" =
  let with_tags n = d [ ("_id", i n); ("state", i (n mod 3)); ("tags", l [ s "a"; s (Printf.sprintf "b%d" (n mod 5)); s "c" ]); ("n", i (n * 7 mod 50)) ] in
  with_docs (List.init 100 with_tags) (fun db c ->
      List.iter (index db c) [ [ ("state", up); ("tags", up); ("n", up) ]; [ ("state", down); ("tags", down); ("n", down) ] ];
      let asks hint sort tag =
        let sort = d sort and selector = d [ ("tags", s tag) ] in
        let what = Printf.sprintf "%s: %s by %s" hint tag (Bson.to_string sort) in
        check_docs what (Engine.find db c ~sort selector) (to_its_end ~most:101 (Engine.cursor db c ~hint ~sort selector) 7)
      in
      List.iter
        (fun hint ->
          List.iter (fun way -> List.iter (asks hint [ ("state", way); ("n", way); ("_id", way) ]) [ "a"; "b3"; "c" ]; asks hint [ ("state", way); ("n", way) ] "b0") [ up; down ])
        [ "state_1_tags_1_n_1"; "state_-1_tags_-1_n_-1" ])

let%test_unit "what has come already does not come again when it gets an array" =
  List.iter
    (fun (sort, came, more) ->
      with_docs (List.init 50 (fun n -> d [ ("_id", i n); ("n", i n) ])) (fun db c ->
          index db c [ ("n", up) ];
          let cursor = Engine.cursor db c ~sort:(d sort) (d [ ("n", d [ ("$gte", i 0) ]) ]) in
          let first = Engine.next cursor 10 in
          ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i came) ]) (set [ ("n", l [ i came; i more ]) ]));
          let others = Engine.next cursor 100 in
          check_eq (Printf.sprintf "%s: %d, now %d as well" (Bson.to_string (d sort)) came more) ~expected:(List.init 50 Fun.id)
            ~got:(List.sort Int.compare (List.filter_map (fun doc -> Bson.get_int doc "_id") (first @ others)))))
    [ ([ ("n", up) ], 3, 30); ([ ("n", down) ], 46, 20); ([ ("n", up); ("_id", down) ], 3, 30); ([ ("n", down); ("_id", up) ], 46, 20) ]
