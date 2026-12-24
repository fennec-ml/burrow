open Burrow_core
open Query

let d = Bson.doc
let i = Bson.int

(* ── Bson: access + new DX ── *)
let%test "get reads a top-level field" = Bson.get (d [ ("a", i 1) ]) "a" = Some (Bson.Int 1)
let%test "get of a missing field is None" = Bson.get (d [ ("a", i 1) ]) "b" = None
let%test "get of a non-document is None" = Bson.get (Bson.str "x") "a" = None
let%test "fields returns the field list" = Bson.fields (d [ ("a", i 1) ]) = [ ("a", Bson.Int 1) ]
let%test "typed accessors" =
  let r = d [ ("s", Bson.str "x"); ("n", i 3); ("f", Bson.float 1.5); ("b", Bson.bool true); ("l", Bson.array [ i 1 ]) ] in
  Bson.get_string r "s" = Some "x"
  && Bson.get_int r "n" = Some 3
  && Bson.get_float r "f" = Some 1.5
  && Bson.get_bool r "b" = Some true
  && Bson.get_list r "l" = Some [ Bson.Int 1 ]
let%test "a time is kept to the millisecond" =
  let at seconds = Bson.get_time (d [ ("at", Bson.time seconds) ]) "at" in
  Bson.time 1766548800.1239 = Date 1766548800124L
  && List.for_all (fun ms -> let s = Int64.to_float ms /. 1000. in Bson.time s = Date ms && at s = Some s) [ 0L; -1L; 1766548800123L; 253402300799999L ]
  && Bson.get_time (d [ ("at", i 5) ]) "at" = None
let%test "object_id_of_string validates 24 hex" =
  Bson.object_id_of_string (String.make 24 'a') = Some (Bson.Object_id (String.make 24 'a'))
  && Bson.object_id_of_string "too-short" = None
  && Bson.object_id_of_string (String.make 24 'z') = None

let%test "an ObjectId in capital letters is the same" =
  let small = "507f1f77bcf86cd7994390ab" in
  let large = String.uppercase_ascii small in
  Bson.oid large = Object_id small
  && Bson.object_id_of_string large = Some (Object_id small)
  && Ejson.of_string (Printf.sprintf {|{"$oid":"%s"}|} large) = Object_id small
let%test "to_string renders a document" = Bson.to_string (d [ ("a", i 1) ]) = "{a: 1}"
let%test "with every digit of a number, and a quote in a text is one of it" =
  Bson.to_string (d [ ("at", Bson.float 1766563300.25); ("said", Bson.str {|"yes" \ no|}) ]) = {|{at: 1766563300.25, said: "\"yes\" \\ no"}|}

(* ── Bson: equality & ordering ── *)
let%test "equal across numeric types" =
  Bson.equal (Bson.int 1) (Bson.float 1.0) && Bson.equal (Bson.int 1) (Bson.int64 1L)
let%test "document equality is order-sensitive" =
  not (Bson.equal (d [ ("a", i 1); ("b", i 2) ]) (d [ ("b", i 2); ("a", i 1) ]))
let%test "nan is one value, as an index needs it to be" = (Bson.equal (Bson.float nan) (Bson.float nan))
let%test "compare orders by BSON type precedence (number before string)" =
  Bson.compare (i 1) (Bson.str "a") < 0 && Bson.compare (Bson.str "a") (i 1) > 0

let%test "equal values have equal hashes" =
  let same (a, b) = Bson.equal a b && Bson.hash a = Bson.hash b in
  let within v = [ v; d [ ("a", v) ]; Bson.array [ v ]; Bson.Code_with_scope ("f", [ ("a", v) ]) ] in
  List.for_all (fun (a, b) -> List.for_all same (List.combine (within a) (within b)))
    [ (i 1, Float 1.); (i 1, Decimal128 "1.0"); (Float 0., Float (-0.)); (Int64 5L, i 5); (Decimal128 "NaN", Float nan); (Symbol "a", String "a") ]

(* ── Id ── *)
let%test "object_id is 24 hex chars" =
  let s = Id.object_id () in
  String.length s = 24 && String.for_all (fun c -> String.contains "0123456789abcdef" c) s
let%prop "random_id has the requested length" = fun (n : int) ->
  let n = n land 63 in
  String.length (Id.random_id ~n ()) = n
let%prop "random_id uses only unmistakable characters" = fun (n : int) ->
  let n = n land 31 in
  String.for_all
    (fun c -> String.contains "23456789ABCDEFGHJKLMNPQRSTWXYZabcdefghijkmnopqrstuvwxyz" c)
    (Id.random_id ~n ())
(* the default stream is self-seeded and independent of the global [Random]: two processes (two
   browser tabs) starting from the same fixed global seed must still mint different ids — they used to
   replay one sequence, colliding optimistic inserts across clients *)
let%test "random_id does not replay the global Random's fixed-seed stream" =
  Random.init 7; let a = Id.random_id () in
  Random.init 7; let b = Id.random_id () in
  a <> b
