(* The array of documents that an answer is sent with, without a value of OCaml for each. *)
open Support

let text (array : Codec.apart) =
  let bytes = Bytes.create array.size in
  ignore (List.fold_left (fun at (piece, n) -> Gathered.copy piece bytes at n; at + n) 0 array.pieces);
  Bytes.to_string bytes

(* without its length and the zero at its end *)
let elements docs = let whole = Codec.assemble [ ("", Raws docs) ] in String.sub whole 10 (String.length whole - 12)

(* until there is no room, in parts as large as they come *)
let rec put all ~most ~bytes = function
  | [] -> 0
  | found when most = 0 -> ignore found; 0
  | found -> (
    match Gathered.put all found ~most ~bytes with 0 -> 0 | n -> n + put all ~most:(most - n) ~bytes (List.filteri (fun i _ -> i >= n) found))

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

let%test_unit "no more than so many, or so many bytes, but one at least" =
  with_documents (List.init 10 (fun _ -> of_size 1000)) (fun found ->
      let size = String.length (of_size 1000) in
      List.iter
        (fun (most, bytes, expected) ->
          let all = Gathered.create () in
          check_eq (Printf.sprintf "%d and %d" most bytes) ~show:string_of_int ~expected ~got:(put all ~most ~bytes found);
          check "a text neither" (expected = 10 || most < 10 || not (Gathered.put_text all (of_size 1000) ~bytes));
          Gathered.drop all)
        [ (3, max_int, 3); (20, max_int, 10); (20, 5 * size, 5); (20, (6 * size) - 1, 5); (20, 1, 1); (0, max_int, 0) ])

let%test_unit "what was given back is not there any more" =
  let all = Gathered.create () in
  ignore (Gathered.put_text all (of_size 10) ~bytes:max_int);
  let array = Gathered.array all in
  Gathered.give_back array;
  Gathered.give_back array;
  List.iter (fun (piece, _) -> check_eq "bytes" ~show:string_of_int ~expected:0 ~got:(Bigarray.Array1.dim piece)) array.pieces

let () = exit (run ())
