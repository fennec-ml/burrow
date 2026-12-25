(* What a page leaves out is refused, and is there again once it is asked for. *)
open Burrow_core

let read = Ejson.of_string
let shops = Minimongo.plain ()

let () =
  let add text = ignore (Minimongo.insert shops (read text)) in
  add {|{"_id": "a", "name": "Den", "cost": 3, "paid": 4, "at": [13.4, 52.5]}|};
  add {|{"_id": "b", "name": "Burrow", "cost": 5, "paid": 4, "at": [2.3, 48.8]}|}

let find text () = List.map (fun d -> Bson.to_string (Option.get (Bson.get d "_id"))) (Minimongo.fetch (Minimongo.find shops ~selector:(read text) ()))
let shown text () = List.map Bson.to_string (Minimongo.fetch (Minimongo.find shops ~fields:(read text) ()))
let changed text () = ignore (Minimongo.update shops (read {|{"_id": "a"}|}) (Array [ read text ])); find {|{"sum": 7}|} ()

let regular =
  [ ("$regex", find {|{"name": {"$regex": "^d", "$options": "i"}}|}, [ {|"a"|} ]);
    ("in $in", (fun () -> find {|{"name": {"$in": [{"$regex": "row$", "$options": ""}]}}|} ()), [ {|"b"|} ]);
    ("in $not", find {|{"name": {"$not": {"$regex": "e"}}}|}, [ {|"b"|} ]) ]

let others =
  [ ("$expr", find {|{"$expr": {"$gt": ["$paid", "$cost"]}}|}, [ {|"a"|} ]);
    ("$jsonSchema", find {|{"$jsonSchema": {"properties": {"cost": {"maximum": 4}}}}|}, [ {|"a"|} ]);
    ("$geoWithin", find {|{"at": {"$geoWithin": {"$centerSphere": [[13.4, 52.5], 0.01]}}}|}, [ {|"a"|} ]);
    ("$geoIntersects", find {|{"at": {"$geoIntersects": {"$geometry": {"type": "Point", "coordinates": [2.3, 48.8]}}}}|}, [ {|"b"|} ]);
    ("$near", find {|{"at": {"$nearSphere": [2, 48]}}|}, [ {|"b"|}; {|"a"|} ]);
    ("a computed field", shown {|{"left": {"$subtract": ["$paid", "$cost"]}}|}, [ {|{_id: "a", left: 1}|}; {|{_id: "b", left: -1}|} ]) ]

let pipeline = ("a pipeline", changed {|{"$set": {"sum": {"$add": ["$cost", "$paid"]}}}|}, [ {|"a"|} ])
let wrong = ref false
let fail name what = wrong := true; prerr_endline (name ^ ": " ^ what)

let is_missing (name, ask, _) =
  match ask () with
  | _ -> fail name "is there, and should not be"
  | exception Refused.Refused (code, _) -> if code <> Query.Vocabulary.missing then fail name ("is refused by number " ^ string_of_int code)

let is_there (name, ask, expected) =
  match ask () with
  | found -> if found <> expected then fail name ("finds " ^ String.concat " " found)
  | exception e -> fail name (Printexc.to_string e)

let () =
  List.iter is_missing (pipeline :: (regular @ others));
  Query.Vocabulary.patterns ();
  List.iter is_there regular;
  List.iter is_missing (pipeline :: others);
  Query.Vocabulary.whole ();
  List.iter is_there others;
  is_missing pipeline;
  ignore (Minimongo.create ());
  is_there pipeline;
  if !wrong then exit 1
