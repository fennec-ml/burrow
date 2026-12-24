(* The array of documents that an answer is sent with, without a value of OCaml for each. *)
open Support

let text (array : Codec.apart) =
  let bytes = Bytes.create array.size in
  ignore (List.fold_left (fun at (piece, n) -> Gathered.copy piece bytes at n; at + n) 0 array.pieces);
  Bytes.to_string bytes

(* without its length and the zero at its end *)
let elements docs = let whole = Codec.assemble [ ("", Raws docs) ] in String.sub whole 10 (String.length whole - 12)

(* until there is no room, in parts as large as they come *)
let rec put ?(by = Gathered.put) all ~most ~bytes = function
  | [] -> 0
  | found when most = 0 -> ignore found; 0
  | found -> (
    match by all found ~most ~bytes with 0 -> 0 | n -> n + put ~by all ~most:(most - n) ~bytes (List.filteri (fun i _ -> i >= n) found))

let with_documents docs f =
  with_table (fun txn table ->
      List.iteri (fun n doc -> L.put txn table (key n) doc) docs;
      f (all txn table ()))

let of_size n = Codec.encode (d [ ("t", Binary { subtype = 0; data = String.make n 'x' }) ])

let%test_unit "it is the array of these documents, however large they are" =
  Random.init 3;
  let any n = List.init n (fun _ -> Codec.encode (Random_bson.document 3)) in
  List.iter
    (fun docs ->
      with_documents docs (fun found ->
          let there = Gathered.create () and texts = Gathered.create () in
          check_eq "all" ~show:string_of_int ~expected:(List.length docs) ~got:(put there ~most:max_int ~bytes:max_int found);
          List.iter (fun doc -> check "each" (Gathered.put_text texts doc ~bytes:max_int)) docs;
          List.iter
            (fun (array : Codec.apart) ->
              check_eq "so many" ~show:string_of_int ~expected:(List.length docs) ~got:array.documents;
              check "the same bytes" (String.equal (elements docs) (text array));
              Gathered.give_back array)
            [ Gathered.array there; Gathered.array texts ]))
    [ []; any 1; any 300; any 12_000; List.map of_size [ 0; 65_000; 600; 70_000; 1; 5_000_000; 300_000; 2 ]; List.map of_size [ 3_000_000; 1 ] ]

let%test_unit "or each of them when it is asked for, and then the memory is given back" =
  Random.init 7;
  let any n = List.init n (fun _ -> Codec.encode (Random_bson.document 3)) in
  List.iter
    (fun docs ->
      with_documents docs (fun found ->
          let all = Gathered.create () in
          ignore (put all ~most:max_int ~bytes:max_int found);
          let pieces = (Gathered.array all).pieces in
          check "the same documents" (List.equal Bson.same (List.map Codec.decode docs) (List.of_seq (Gathered.decoded all)));
          check "and nothing is held" (List.for_all (fun (piece, _) -> Bigarray.Array1.dim piece = 0) pieces)))
    [ []; any 1; any 300; any 5000; List.map of_size [ 0; 65_000; 600; 70_000; 1; 5_000_000; 300_000; 2 ] ]

let shown projection = Option.get (Shown.of_query (Observer.query (Backend.query ~fields:projection ())))
let picking shown all = Gathered.pick all shown

let%test_unit "some of what is in them, whether C does it or OCaml, in pieces that are full now and then" =
  Random.init 5;
  let filled n = List.init n (fun k -> ("f" ^ string_of_int k, Bson.Int k)) in
  let large = Codec.encode (d (("t", String (String.make 600_000 'x')) :: filled 3000)) in
  let many n = Codec.encode (d [ ("n", Int n); ("l", Array (List.init n (fun k -> d [ ("k", Bson.Int k); ("t", String "some text") ]))) ]) in
  let docs = List.init 300 (fun _ -> Codec.encode (Random_bson.document 3)) @ [ large; Codec.encode (d []); large; Codec.encode (d (filled 9000)) ] @ List.init 200 many in
  let names l = d (List.map (fun (name, _) -> (name, Bson.Int 1)) l) in
  with_documents docs (fun found ->
      List.iter
        (fun projection ->
          let shown = shown projection in
          let all = Gathered.create () in
          check_eq "all" ~show:string_of_int ~expected:(List.length docs) ~got:(put ~by:(picking shown) all ~most:max_int ~bytes:max_int found);
          let array = Gathered.array all in
          check "the same bytes" (String.equal (elements (List.map (Shown.encode shown) found)) (text array));
          Gathered.give_back array)
        [ d [ ("a", Int 1) ]; d [ ("a", Int 0) ]; d [ ("t", Int 0) ]; d [ ("t", Int 1); ("f2999", Int 1) ]; d [ ("l.k", Int 1) ]; d [ ("l.t", Int 0); ("f1", Int 0) ];
          d [ ("l", d [ ("$slice", Int (-50)) ]) ]; names (filled 64); names (filled 200) ])

let%test_unit "no more than so many, or so many bytes, but one at least" =
  with_documents (List.init 10 (fun _ -> of_size 1000)) (fun found ->
      let size = String.length (of_size 1000) in
      List.iter
        (fun (most, bytes, expected) ->
          let all = Gathered.create () in
          check_eq (Printf.sprintf "%d and %d" most bytes) ~show:string_of_int ~expected ~got:(put all ~most ~bytes found);
          check "a text neither" (expected = 10 || most < 10 || not (Gathered.put_text all (of_size 1000) ~bytes));
          Gathered.drop all;
          let picked = Gathered.create () in
          check_eq "with their fields" ~show:string_of_int ~expected ~got:(put ~by:(picking (shown (d [ ("t", Int 1); ("u", Int 1) ]))) picked ~most ~bytes found);
          let none = Gathered.create () in
          let expected = if bytes < 10 then 1 else min most 10 in
          check_eq "without them" ~show:string_of_int ~expected ~got:(put ~by:(picking (shown (d [ ("u", Int 1) ]))) none ~most ~bytes found);
          Gathered.drop picked;
          Gathered.drop none)
        [ (3, max_int, 3); (20, max_int, 10); (20, 5 * size, 5); (20, (6 * size) - 1, 5); (20, 1, 1); (0, max_int, 0) ])

let%test_unit "what was given back is not there any more" =
  let all = Gathered.create () in
  ignore (Gathered.put_text all (of_size 10) ~bytes:max_int);
  let array = Gathered.array all in
  Gathered.give_back array;
  Gathered.give_back array;
  List.iter (fun (piece, _) -> check_eq "bytes" ~show:string_of_int ~expected:0 ~got:(Bigarray.Array1.dim piece)) array.pieces
