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
  check "what is short is shown whole" (Bson.brief (doubled 3 (i 1)) = Bson.to_string (doubled 3 (i 1)));
  let run e = Expr.run (Expr.compile e) (d [ ("a", one ()); ("b", one ()) ]) in
  ends "in a set" (fun () -> run (d [ ("$setUnion", l [ l [ s "$a" ]; l [ s "$b" ] ]) ]));
  ends "as a hashed key" (fun () -> run (d [ ("$toHashedIndexKey", s "$a") ]));
  ends "as the key of an index" (fun () -> Key_codec.encode (one ()));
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

let () = exit (run ())
