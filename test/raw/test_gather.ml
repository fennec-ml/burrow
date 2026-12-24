(* The fields of many documents, gathered in one go through each, against what a path has in them. *)
open Support

external at_the_end : Raw.t list -> int -> Raw.t list = "burrow_test_at_the_end"
external gather : Query.Path.t array -> int -> int -> Raw.t list -> (int * int * int * int) list list = "burrow_test_gather"

type found = Value of Bson.t | Absent | Inside of int * Bson.t | Odd

let show_found = function
  | Value v -> show v
  | Absent -> "nothing"
  | Inside (names, v) -> Printf.sprintf "%d names to %s" names (show v)
  | Odd -> "not known"

let same_found a b = match (a, b) with Value a, Value b -> Bson.same a b | Inside (n, a), Inside (m, b) -> n = m && Bson.same a b | a, b -> a = b

(* what an expression has at the path, but that it stops at an array *)
let at path doc =
  let rec go names (path : Query.Path.t option) (v : Bson.t) =
    match (path, v) with
    | None, v -> Value v
    | Some _, Array _ -> Inside (names, v)
    | Some path, Document fields -> ( match List.find_opt (fun (name, _) -> name = path.name) fields with Some (_, v) -> go (names + 1) path.rest v | None -> Absent)
    | Some _, _ -> Absent
  in
  go 0 (Some path) doc

let read (kind, names, at, size) =
  match kind with
  | 0 -> Absent
  | 0x81 -> Inside (names, Raw.value ~at ~size ~kind:4)
  | 0x82 -> Odd
  | kind -> Value (Raw.value ~at ~size ~kind)

(* [each]: only so many are asked for the fields that do not decide *)
let compare_found what ?(each = 1) ~deciding paths raws expected =
  if List.length raws * List.length paths > 256 * 64 then fail "more than the test has room for";
  let found = List.rev (gather (Array.of_list (List.map Query.Path.parse paths)) deciding each raws) in
  let one n expected found =
    let wanted = List.filteri (fun f _ -> f < deciding || n mod 256 mod each = 0) (List.combine paths expected) in
    List.iter2 (fun (path, expected) found -> check_eq (Printf.sprintf "%s: %s of document %d" what path n) ~show:show_found ~equal:same_found ~expected ~got:(read found)) wanted found
  in
  List.iteri (fun n (expected, found) -> one n expected found) (List.combine expected found)

let put_all txn table bytes = L.clear txn table; List.iteri (fun n bytes -> L.put txn table (key n) bytes) bytes; all txn table ()

let%test_unit "random paths in random documents" =
  Random.init 11;
  with_table (fun txn table ->
      for round = 1 to 150 do
        let docs = List.init (if round mod 10 = 0 then 700 else 1 + Random.int 40) (fun _ -> Random_bson.document 3) in
        let paths = List.sort_uniq compare (List.init (1 + Random.int 12) (fun _ -> Random_bson.path ())) in
        let expected = List.map (fun doc -> List.map (fun path -> at (Query.Path.parse path) doc) paths) docs in
        let raws = put_all txn table (List.map Codec.encode docs) in
        List.iter (fun each -> compare_found "found" ~each ~deciding:(Random.int (List.length paths + 1)) paths raws expected) [ 1; 2; 9 ]
      done)

(* Some bytes behind a document are read with it, but only if they are there. *)
let%test_unit "documents at the end of what there is" =
  Random.init 12;
  with_table (fun txn table ->
      for before = 0 to 20 do
        let ends : Bson.t list = [ Null; Bson.int 1; Bson.str ""; Bson.bool true; Bson.doc []; Regex { pattern = ""; options = "" }; Bson.str "some text" ] in
        let docs = List.concat_map (fun last -> List.map (fun name -> d [ ("a", Bson.int before); (name, last) ]) [ ""; "b"; "seven77"; "eighty88"; "a name that is longer" ]) ends in
        let docs = docs @ List.init 30 (fun _ -> Random_bson.document 2) in
        let paths = [ "a"; "b"; "seven77"; "eighty88"; "a name that is longer"; "not there" ] in
        let raws = List.rev (at_the_end (put_all txn table (List.map Codec.encode docs)) before) in
        let expected = List.map (fun doc -> List.map (fun path -> at (Query.Path.parse path) doc) paths) docs in
        List.iter (fun deciding -> compare_found "at the end" ~each:3 ~deciding paths raws expected) [ 0; 1; 6 ]
      done)

(* The first eight bytes of a name say who it can be, and many can have the same. *)
let%test_unit "names that every document has of its own, long ones, and very many" =
  with_table (fun txn table ->
      let long = String.make 300 'x' in
      let doc n =
        let own k = (Printf.sprintf "own %d of %d" k n, Bson.int k) in
        d [ own 0; ("a", Bson.int n); own 1; (long ^ "y", Null); (long, d [ own 2; ("eighty88", Bson.str "deep"); own 3 ]); ("seven77", Bson.bool true); own 4; ("last", Bson.int (-n)) ]
      in
      let docs = List.init 600 doc and paths = [ "last"; "a"; long ^ ".eighty88"; "seven77"; "no"; long ^ "z" ] in
      let expected = List.map (fun doc -> List.map (fun path -> at (Query.Path.parse path) doc) paths) docs in
      compare_found "own names" ~deciding:2 paths (put_all txn table (List.map Codec.encode docs)) expected;
      let names = List.init 700 (Printf.sprintf "itemPrice%d") in
      let doc n = d (List.filteri (fun k _ -> (k + n) mod 3 > 0) (List.map (fun name -> (name, Bson.str (name ^ string_of_int n))) (if n mod 2 = 0 then names else List.rev names))) in
      let docs = List.init 10 doc in
      compare_found "alike" ~deciding:300 names (put_all txn table (List.map Codec.encode docs)) (List.map (fun doc -> List.map (fun path -> at (Query.Path.parse path) doc) names) docs))

(* What was found before that is good, and the rest is for OCaml, which says what is wrong. *)
let%test_unit "broken documents" =
  let names = List.init 10 (Printf.sprintf "f%d") in
  let whole = Codec.encode (d (List.map (fun name -> (name, Bson.int 7)) names)) in
  let changed at c = let b = Bytes.of_string whole in Bytes.set b at c; Bytes.to_string b in
  (* each field has eight bytes: its type, its name and a zero, and the number *)
  let broken = changed (4 + (5 * 8)) '\x20' in
  let nested inner = let inner_size = String.length inner in
    let b = Buffer.create 100 in
    let size = 4 + 3 + inner_size + 7 + 1 in
    Buffer.add_int32_le b (Int32.of_int size); Buffer.add_string b "\003a\000"; Buffer.add_string b inner;
    Buffer.add_string b "\016z\000"; Buffer.add_int32_le b 9l; Buffer.add_char b '\000';
    Buffer.contents b
  in
  let wrong_size = changed 0 '\x50' and no_end = changed (String.length whole - 1) '\x01' in
  (* there are only two bytes for the size of the array, and behind the document there are zeros *)
  let cut = "\x0b\000\000\000\004z\000\002\000\000\000" in
  with_table (fun txn table ->
      (* the first one lies at the end of a page, where there is less room for it *)
      let compare_one what bytes paths expected =
        let times = List.init 7 ignore in
        compare_found what ~deciding:0 paths (put_all txn table (List.map (fun () -> bytes) times)) (List.map (fun () -> expected) times)
      in
      let seven = Value (Bson.int 7) in
      compare_one "a type that there is not" broken names (List.init 10 (fun n -> if n < 5 then seven else Odd));
      compare_one "it is not come upon" broken [ "f4"; "f0" ] [ seven; seven ];
      compare_one "inside of another one" (nested broken) [ "a.f1"; "a.f8"; "z"; "no" ] [ seven; Odd; Value (Bson.int 9); Absent ];
      compare_one "a size that is wrong" wrong_size [ "f1"; "no" ] [ Odd; Odd ];
      compare_one "it does not end with a zero" no_end [ "f1"; "no" ] [ seven; Odd ];
      let zeros_behind = at_the_end (put_all txn table [ cut ]) 20 in
      compare_found "an array without room for its size" ~deciding:0 [ "z"; "no" ] zeros_behind [ [ Odd; Odd ] ])
