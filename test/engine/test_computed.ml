(* What an expression says of each document is computed for many of them at once, where they lie. It is the same as for one after the other, whatever a query wants of
   them, and nobody comes to a mistake that nobody has asked for. *)
open Support

let pick l = List.nth l (Random.int (List.length l))
let expr op a b = ("$expr", d [ (op, l [ a; b ]) ])
let of_two op a b = d [ (op, l [ a; b ]) ]
let any_case () = Query.Vars.make ~collation:(d [ ("locale", s "en"); ("strength", i 2) ]) []

let document k =
  let some name v = if Random.int 12 = 0 then [] else [ (name, v) ] in
  let price () : Bson.t = pick [ Bson.Int (Random.int 90); Float (float_of_int (Random.int 900) /. 8.); Int64 (Int64.of_int (Random.int 90)); Null; Decimal128 "12.50" ] in
  d ([ ("_id", i k); ("shop", i (Random.int 6)) ] @ some "price" (price ()) @ some "cost" (price ()) @ some "count" (i (Random.int 9))
     @ some "name" (s (pick [ "ada"; "Ada"; "bob"; "a long name that is not like the others" ])) @ some "tags" (l (List.init (Random.int 3) (fun _ -> i (Random.int 9)))))

let computed () =
  let total = of_two "$multiply" (s "$price") (s "$count") in
  pick
    [ expr "$gt" (s "$price") (s "$cost"); expr "$gte" total (i 200); expr "$ne" (d [ ("$ifNull", l [ s "$price"; i 7 ]) ]) (s "$cost");
      expr "$lt" (d [ ("$size", d [ ("$ifNull", l [ s "$tags"; l [] ]) ]) ]) (s "$count"); expr "$eq" (d [ ("$toLower", s "$name") ]) (s "ada");
      expr "$eq" (s "$name") (of_two "$ifNull" (s "$nobody") (s "ADA"));
      (* this one only OCaml knows *)
      expr "$gt" (d [ ("$sum", d [ ("$map", d [ ("input", s "$tags"); ("in", of_two "$multiply" (s "$$this") (s "$count")) ]) ]) ]) (i 20) ]

let query () =
  let shop () = ("shop", pick [ i (Random.int 6); d [ ("$gte", i (Random.int 6)) ]; d [ ("$in", l [ i 1; i 4 ]) ] ]) in
  match Random.int 8 with
  | 0 | 1 -> [ computed () ]
  | 2 | 3 -> [ shop (); computed () ]
  | 4 -> [ ("name", d [ ("$regex", s "D"); ("$options", s "i") ]); computed () ]
  | 5 -> [ ("$or", l [ d [ shop () ]; d [ computed () ] ]) ]
  | 6 -> [ ("$nor", l [ d [ shop (); computed () ]; d [ computed () ] ]) ]
  | _ -> [ ("$and", l [ d [ computed () ]; d [ computed (); ("price", d [ ("$gt", i 5) ]) ] ]) ]

let%test_unit "the same documents as one after the other, and nothing more is read for them" =
  Random.init 17;
  let docs = List.init 1500 document in
  let found = ref 0 in
  with_docs docs (fun db c ->
      List.iter (index db c) [ [ ("shop", up); ("price", down) ]; [ ("count", up) ] ];
      for _ = 1 to 120 do
        let q = query () and most = pick [ 1; 40; 300; 3000 ] and skip = pick [ 0; 0; 5; 260 ] in
        let sort = pick [ [ ("_id", up) ]; [ ("price", down); ("_id", up) ]; [ ("count", up); ("_id", down) ]; [ ("name", up); ("_id", up) ] ] in
        let vars = if Random.int 3 = 0 then any_case () else Query.Vars.none in
        let expected = expected ~vars ~sort:(d sort) docs q in
        let ask few =
          Reader.few := few;
          let sorted, keys, documents = looking (fun effort -> Engine.find db ~effort ~vars ~sort:(d sort) ~skip ~limit:most c (d q)) in
          let how = Printf.sprintf "%s sort %s skip %d limit %d, few %d" (Bson.to_string (d q)) (Bson.to_string (d sort)) skip most few in
          check_docs how (take most (drop skip expected)) sorted;
          let n, its_keys, its_documents = looking (fun effort -> Engine.count db ~effort ~vars ~most c (d q)) in
          check_eq (how ^ ", counted") ~show:string_of_int ~expected:(min most (List.length expected)) ~got:n;
          let some, _, _ = looking (fun effort -> Engine.find db ~effort ~vars ~limit:most c (d q)) in
          check (how ^ ", in no order") (List.length some = min most (List.length expected) && List.for_all (fun x -> List.exists (Bson.same x) expected) some);
          (keys, documents, its_keys, its_documents)
        in
        found := !found + List.length expected;
        let spent = Fun.protect ~finally:(fun () -> Reader.few := 0) (fun () -> List.map ask [ 0; 8; 300 ]) in
        check (Bson.to_string (d q) ^ " takes the same") (List.for_all (( = ) (List.hd spent)) spent)
      done);
  check (Printf.sprintf "%d found" !found) (!found > 30_000)

let%test_unit "what is skipped is passed over in large steps" =
  with_docs (List.init 3000 document) (fun db c ->
      let sort = d [ ("count", up); ("_id", up) ] and q = d [ expr "$ne" (of_two "$ifNull" (s "$price") (i 7)) (s "$cost") ] and steps = ref 0 in
      let cursor = Engine.cursor db ~sort ~skip:2000 ~limit:3 c q in
      let found = Engine.next ~pace:(fun () -> incr steps) cursor 1 in
      check_docs "the first behind them" (Engine.find db ~sort ~skip:2000 ~limit:1 c q) found;
      check (Printf.sprintf "%d steps" !steps) (!steps < 100))

(* A document that comes behind the last one that is wanted is looked at by nobody. *)
let%test_unit "a mistake behind the last one that is wanted" =
  let docs = List.init 1000 (fun k -> d [ ("_id", i k); ("a", i (1000 - k)); ("by", i (if k = 700 then 0 else 2)) ]) in
  let q = d [ expr "$gt" (of_two "$divide" (s "$a") (s "$by")) (i 0) ] in
  let from k n = List.init n (fun j -> string_of_int (k + j)) in
  with_docs docs (fun db c ->
      let ask few =
        Reader.few := few;
        let find ?sort ?skip limit = Engine.find db ?sort:(Option.map d sort) ?skip ~limit c q and refused f = refused 2 f in
        check_ids "the first ones" (from 0 10) (find 10);
        check_ids "up to the one before" (from 0 700) (find 700);
        check_ids "some of them" (from 600 100) (find ~skip:600 100);
        refused (fun () -> find 701);
        refused (fun () -> find ~skip:699 2);
        check_ids "from the other end" (List.rev (from 701 299)) (find ~sort:[ ("_id", down) ] 299);
        (* before it is known who is first, all of them have to be asked *)
        refused (fun () -> find ~sort:[ ("a", up) ] 1);
        check_eq "so many at most" ~show:string_of_int ~expected:700 ~got:(Engine.count db ~most:700 c q);
        refused (fun () -> Engine.count db c q);
        let cursor = Engine.cursor db c q in
        check_ids "in parts, the first" (from 0 650) (Engine.next cursor 650);
        check_ids "and the second" (from 650 50) (Engine.next cursor 50);
        refused (fun () -> Engine.next cursor 50)
      in
      Fun.protect ~finally:(fun () -> Reader.few := 0) (fun () -> List.iter ask [ 0; 8; 300 ]))

(* Whoever asks once more for each of many documents has no more in hand at the end than at the beginning. *)
let%test_unit "what it takes is given back" =
  with_docs (List.init 400 document) (fun db c ->
      let asked = d [ expr "$and" (of_two "$gt" (s "$price") (s "$cost")) (of_two "$ne" (s "$_id") (s "$$n")) ] in
      let ask what pipeline =
        let its = d [ ("$lookup", d [ ("from", s "t"); ("let", d [ ("n", s "$_id") ]); ("pipeline", l pipeline); ("as", s "its") ]) ] in
        let most_of outer =
          let before = Raw.held () and most = ref 0 in
          let pace () = most := Int.max !most (Raw.held () - before) in
          ignore (Engine.aggregate db ~pace c [ d [ ("$limit", i outer) ]; its ]);
          !most
        in
        let few = most_of 10 and many = most_of 200 in
        check (Printf.sprintf "%s: %d bytes for ten, and %d for two hundred" what few many) (few > 0 && many < 3 * few)
      in
      let found = d [ ("$match", asked) ] in
      ask "the first ones" [ found; d [ ("$limit", i 3) ] ];
      ask "in an order" [ found; d [ ("$sort", d [ ("count", up) ]) ]; d [ ("$limit", i 3) ] ])
