(* The table must find every query that matches. That it does not find many others is what it is for. *)
open Burrow_core

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let l = Bson.array
let compile fields = Query.Matcher.compile (d fields)

let found routes docs =
  let all = ref [] in
  Routes.find routes (List.map d docs) (fun x -> all := x :: !all);
  List.sort_uniq compare !all

let table selectors =
  let routes = Routes.create () in
  List.iteri (fun n selector -> ignore (Routes.add routes (compile selector) n)) selectors;
  routes

let finds selectors doc expected = Hunt_unit.check_eq (Bson.to_string (d doc)) ~expected ~got:(found (table selectors) [ doc ])

let%test_unit "by the value of a field" =
  let rooms = [ [ ("room", s "a") ]; [ ("room", s "b") ]; [ ("room", d [ ("$in", l [ s "b"; s "c" ]) ]) ]; [ ("n", i 1) ]; [ ("a.b", i 1) ] ] in
  finds rooms [ ("room", s "a") ] [ 0 ];
  finds rooms [ ("room", s "b") ] [ 1; 2 ];
  finds rooms [ ("room", l [ s "c"; s "a" ]) ] [ 0; 2 ];
  finds rooms [ ("n", Bson.float 1.) ] [ 3 ];
  finds rooms [ ("a", l [ d [ ("b", i 2) ]; d [ ("b", i 1) ] ]) ] [ 4 ];
  finds rooms [ ("x", i 1) ] []

let%test_unit "those that ask for no value are always found" =
  let all = [ []; [ ("n", d [ ("$gt", i 1) ]) ]; [ ("gone", Bson.Null) ]; [ ("$nor", l [ d [ ("a", i 1) ] ]) ]; [ ("a", i 1) ] ] in
  finds all [ ("n", i 0) ] [ 0; 1; 2; 3 ];
  finds all [ ("a", i 1) ] [ 0; 1; 2; 3; 4 ]

let%test_unit "one part of an and is enough, of an or it takes all" =
  let mine = d [ ("owner", s "me") ] and shared = d [ ("members", d [ ("$elemMatch", d [ ("id", s "me"); ("active", Bson.bool true) ]) ]) ] in
  let open_ = ("archived", Bson.bool false) in
  let boards = [ [ open_; ("$or", l [ mine; shared ]) ]; [ ("$or", l [ mine; d [ ("n", d [ ("$gt", i 1) ]) ] ]) ] ] in
  let routes = table (List.init 5 (fun _ -> [ open_ ]) @ boards) in
  let only doc = List.filter (fun n -> n >= 5) (found routes [ open_ :: doc ]) in
  Hunt_unit.check_eq "mine" ~expected:[ 5; 6 ] ~got:(only [ ("owner", s "me") ]);
  Hunt_unit.check_eq "shared" ~expected:[ 5; 6 ] ~got:(only [ ("members", l [ d [ ("id", s "you") ]; d [ ("id", s "me") ] ]) ]);
  Hunt_unit.check_eq "of others" ~expected:[ 6 ] ~got:(only [ ("owner", s "you") ])

let%test_unit "under the value that the fewest ask for" =
  let routes = table (List.init 1000 (fun n -> [ ("kind", s "message"); ("room", i n) ])) in
  let here = found routes [ [ ("kind", s "message"); ("room", i 7) ] ] in
  Hunt_unit.check "found" (List.mem 7 here);
  Hunt_unit.check "with one other at most" (List.length here <= 2)

let%test_unit "whole documents and arrays are values too" =
  let whole = [ [ ("at", d [ ("x", i 1); ("y", i 2) ]) ]; [ ("tags", l [ i 1; i 2 ]) ] ] in
  finds whole [ ("at", d [ ("x", i 1); ("y", i 2) ]) ] [ 0 ];
  finds whole [ ("tags", l [ i 1; i 2 ]) ] [ 1 ];
  finds whole [ ("tags", l [ l [ i 1; i 2 ] ]) ] [ 1 ]

let%test_unit "whoever is taken out is not found, and leaves nothing" =
  let routes = Routes.create () in
  let add fields x = Routes.add routes (compile fields) x in
  let same = [ ("$or", l [ d [ ("a", i 1); ("b", d [ ("$gt", i 0) ]) ]; d [ ("a", i 1); ("c", d [ ("$gt", i 0) ]) ] ]) ] in
  let one = add same 1 and two = add [ ("a", i 1) ] 2 and three = add [] 3 in
  Hunt_unit.check_eq "all" ~expected:[ 1; 2; 3 ] ~got:(found routes [ [ ("a", i 1) ] ]);
  Routes.remove routes one;
  Hunt_unit.check_eq "without the first" ~expected:[ 2; 3 ] ~got:(found routes [ [ ("a", i 1) ] ]);
  Routes.remove routes two;
  Routes.remove routes three;
  Hunt_unit.check_eq "none" ~expected:[] ~got:(found routes [ [ ("a", i 1) ] ])

let%test_unit "whatever matches is found" =
  let random = Random.State.make [| 7 |] in
  let pick options = List.nth options (Random.State.int random (List.length options)) in
  let value () = pick [ i 1; i 2; s "x"; Bson.float 1.; Bson.Null; l [ i 1; s "x" ]; l []; d [ ("a", i 1) ] ] in
  let rec doc depth =
    d (List.filter_map (fun name -> if Random.State.bool random then Some (name, if depth > 0 && Random.State.int random 3 = 0 then pick [ doc (depth - 1); l [ doc (depth - 1); value () ] ] else value ()) else None) [ "a"; "b"; "c" ])
  in
  let rec selector depth =
    let field () = pick [ "a"; "b"; "a.b"; "a.b.c"; "a.0"; "c.a" ] in
    let condition () =
      match Random.State.int random 6 with
      | 0 -> d [ ("$in", l [ value (); value () ]) ]
      | 1 -> d [ ("$gt", i 1) ]
      | 2 -> d [ ("$elemMatch", d [ (pick [ "a"; "b" ], value ()) ]) ]
      | 3 -> d [ ("$ne", value ()) ]
      | _ -> value ()
    in
    match Random.State.int random (if depth = 0 then 2 else 4) with
    | 2 -> d [ ("$or", l [ selector (depth - 1); selector (depth - 1) ]) ]
    | 3 -> d [ ("$and", l [ selector (depth - 1); selector (depth - 1) ]) ]
    | _ -> d (List.sort_uniq (fun (a, _) (b, _) -> compare a b) [ (field (), condition ()); (field (), condition ()) ])
  in
  let selectors = Array.init 300 (fun _ -> Query.Matcher.compile (selector 2)) in
  let routes = Routes.create () in
  Array.iteri (fun n m -> ignore (Routes.add routes m n)) selectors;
  let asked = ref 0 and matching = ref 0 in
  for _ = 1 to 2000 do
    let doc = doc 2 in
    let here = Hashtbl.create 64 in
    Routes.find routes [ doc ] (fun n -> Hashtbl.replace here n ());
    asked := !asked + Hashtbl.length here;
    Array.iteri
      (fun n m ->
        if Query.Matcher.matches m doc then begin
          incr matching;
          if not (Hashtbl.mem here n) then Hunt_unit.check (Printf.sprintf "%s finds %s" (Bson.to_string doc) (Bson.to_string (Query.Matcher.source m))) false
        end)
      selectors
  done;
  Hunt_unit.check "and it is not all of them" (!matching > 0 && !asked < 300 * 2000 / 2)

let () = exit (Hunt_unit.run ())
