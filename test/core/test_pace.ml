(* What takes long inside of one value asks whether it is to go on. *)
open Hunt_unit
open Burrow_core
open Query

exception Over

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let l = Bson.array

(* ends after so many questions, for none of these would ever end *)
let asked_within most f =
  let n = ref 0 in
  Pace.make_room := (fun () -> incr n; if !n > most then raise Over);
  Fun.protect f ~finally:(fun () -> Pace.make_room := ignore)

let ends what f = check_raises what (fun e -> e = Over) (fun () -> asked_within 100 f)

(* a value that has another one in it twice, which has another one in it twice ... *)
let rec doubled n inside = if n = 0 then inside else let v = doubled (n - 1) inside in l [ v; v ]
let rec doubled_document n = if n = 0 then d [ ("a", i 1) ] else let v = doubled_document (n - 1) in d [ ("a", l [ v; v ]) ]
let path n = String.concat "." (List.init n (fun _ -> "a"))

let%test_unit "a value whose parts are in it twice" =
  let one () = doubled 60 (i 1) in
  ends "comparing" (fun () -> Bson.compare (one ()) (one ()));
  ends "hashing" (fun () -> Bson.hash (one ()));
  check "but not with itself" (let v = one () in asked_within 1 (fun () -> Bson.compare v v) = 0);
  check "its beginning is shown" (String.length (Bson.brief (one ())) < 11_000);
  let long = Bson.brief (Bson.str (String.concat "" ("-" :: List.init 100_000 (Fun.const "ü")))) in
  check "and that of a long text, up to a whole letter" (String.length long < 11_000 && String.is_valid_utf_8 long);
  check "what is short is shown whole" (Bson.brief (doubled 3 (i 1)) = Bson.to_string (doubled 3 (i 1)));
  let run e = Expr.run (Expr.compile e) (d [ ("a", one ()); ("b", one ()) ]) in
  ends "in a set" (fun () -> run (d [ ("$setUnion", l [ l [ s "$a" ]; l [ s "$b" ] ]) ]));
  ends "as a hashed key" (fun () -> run (d [ ("$toHashedIndexKey", s "$a") ]));
  ends "as the key of an index" (fun () -> Key_codec.encode (one ()));
  ends "with sort keys for its texts" (fun () -> Collation.value (Some { document = Null; key = Fun.id; letters = [||] }) (one ()));
  check_raises "as BSON" (function Refused.Refused (10334, _) -> true | _ -> false) (fun () -> Codec.encode (d [ ("a", doubled 23 (i 1)) ]));
  check_raises "its size" (function Refused.Refused (10334, _) -> true | _ -> false) (fun () -> Codec.length (d [ ("a", doubled 23 (i 1)) ]));
  check_raises "as a text" (function Refused.Refused (10334, _) -> true | _ -> false) (fun () -> run (d [ ("$toString", s "$a") ]))

let%test_unit "paths through documents that are in others twice" =
  let doc = doubled_document 60 in
  let stage s = List.length (Aggregate.run (Aggregate.compile [ d s ]) (List.to_seq [ doc ])) in
  ends "an expression" (fun () -> stage [ ("$project", d [ ("v", s ("$" ^ path 61)) ]) ]);
  ends "a selector" (fun () -> stage [ ("$match", d [ (path 61, i 5) ]) ]);
  ends "a projection" (fun () -> stage [ ("$project", d [ (path 61, i 1) ]) ]);
  ends "$redact" (fun () -> stage [ ("$redact", s "$$DESCEND") ]);
  ends "an order" (fun () -> stage [ ("$sort", d [ (path 61, i 1) ]) ]);
  let rec schema n = if n = 0 then d [] else d [ ("properties", d [ ("a", d [ ("items", schema (n - 1)) ]) ]) ] in
  ends "a schema" (fun () -> stage [ ("$match", d [ ("$jsonSchema", schema 60) ]) ])

let%test_unit "long lists, texts and patterns" =
  let run e = Expr.run (Expr.compile e) (d [ ("a", s (String.make 60 'a')) ]) in
  let range n = d [ ("$range", l [ i 0; i n ]) ] in
  let map input inside = d [ ("$size", d [ ("$map", d [ ("input", input); ("in", inside) ]) ]) ] in
  ends "a map in a map" (fun () -> run (map (range 10_000) (map (range 10_000) (s "$$this"))));
  ends "a pattern" (fun () -> run (d [ ("$regexMatch", d [ ("input", s "$a"); ("regex", s "(a*)*(a*)*(a*)*b\\1") ]) ]));
  ends "a sort" (fun () -> run (d [ ("$sortArray", d [ ("input", range 1_000_000); ("sortBy", i (-1)) ]) ]))

(* Of so many parts each takes a moment only, and all of them together much longer than anyone is to wait. *)
let n = 10_000

let%test_unit "what has very many parts" =
  let asks ?(least = n / 256) what f =
    let asked = ref 0 in
    Pace.make_room := (fun () -> incr asked);
    Fun.protect f ~finally:(fun () -> Pace.make_room := ignore);
    check (Printf.sprintf "%s asks %d times" what !asked) (!asked >= least)
  in
  let name k = Printf.sprintf "f%d" k in
  let each f = List.init n f and fields f = d (List.init n (fun k -> (name k, f k))) in
  let doc = d [ ("o", fields i); ("l", l (each i)); ("docs", l (each (fun k -> d [ ("a", i k) ]))) ] in
  let bytes = Codec.encode doc in
  asks "writing" (fun () -> ignore (Codec.encode doc));
  asks "measuring" (fun () -> ignore (Codec.length doc));
  asks "reading" ~least:(String.length bytes / 40_000) (fun () -> ignore (Codec.decode bytes));
  let expression what e = asks what (fun () -> ignore (Expr.run (Expr.compile e) doc)) in
  let paths = each (fun _ -> s "$o.f1") in
  List.iter (fun op -> expression op (d [ (op, l paths) ])) [ "$sum"; "$add"; "$max"; "$and" ];
  List.iter (fun op -> expression op (d [ (op, l (each (fun _ -> s "$none"))) ])) [ "$ifNull"; "$or"; "$concatArrays" ];
  expression "an array of paths" (l paths);
  expression "$in" (d [ ("$in", l [ s "$o"; d [ ("$literal", l (each i)) ] ]) ]);
  expression "$zip" (d [ ("$zip", d [ ("inputs", l (each (fun _ -> l [ s "$o.f1" ]))) ]) ]);
  expression "$switch" (d [ ("$switch", d [ ("branches", l (each (fun k -> d [ ("case", s "$none"); ("then", i k) ]))); ("default", i 0) ]) ]);
  expression "$sortArray" (d [ ("$sortArray", d [ ("input", l [ d []; d [] ]); ("sortBy", fields (fun _ -> i 1)) ]) ]);
  expression "$regexFindAll" (d [ ("$regexFindAll", d [ ("input", s (String.make n 'a')); ("regex", s "a") ]) ]);
  let update what u = asks what (fun () -> ignore (Modifier.apply (Modifier.compile (d u)) doc)) in
  update "$rename" [ ("$rename", d (List.init n (fun k -> ("o." ^ name k, s ("p." ^ name k))))) ];
  update "$set in documents of an array" [ ("$set", d [ ("docs.$[].a", i 0) ]) ];
  let selector what q = asks what (fun () -> ignore (Matcher.matches (Matcher.compile (d q)) doc)) in
  selector "patterns, at an array" [ ("l", d [ ("$in", l [ Regex { pattern = "a"; options = "" } ]) ]) ];
  let schema what of_ = selector what [ ("$jsonSchema", d [ ("properties", d [ of_ ]) ]) ] in
  schema "items of a schema" ("l", d [ ("items", d [ ("bsonType", s "int") ]) ]);
  schema "no two items alike" ("l", d [ ("uniqueItems", Bson.bool true) ]);
  schema "patterns of a schema" ("o", d [ ("patternProperties", d [ ("^g", d []) ]) ]);
  let window = [ ("sortBy", d [ ("a", i 1) ]); ("output", fields (fun _ -> d [ ("$sum", i 1) ])) ] in
  asks "the outputs of a window" (fun () -> ignore (Aggregate.compile [ d [ ("$setWindowFields", d window) ] ]));
  let sums = Aggregate.compile [ d [ ("$group", d (("_id", Bson.Null) :: List.init n (fun k -> (name k, d [ ("$sum", s ("$o." ^ name k)) ])))) ] ] in
  asks "a document for the outputs of a group" (fun () -> ignore (List.length (Aggregate.run sums (Seq.return doc))))
