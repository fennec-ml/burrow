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

(* As OCaml has it, which looks for as many fields as there are names. *)
let shown (fields : Query.Projection.copied) raw =
  let without names =
    let left = ref (List.length names) in
    let is_left_out (name, _) = !left > 0 && List.mem name names && (decr left; true) in
    d (List.filter (fun field -> not (is_left_out field)) (Bson.fields (Raw.decode raw)))
  in
  Codec.encode (match fields with Only names -> Raw.decode ~only:names raw | Without names -> without names)

let picking fields all = Gathered.pick all fields ~encode:(shown fields)

let%test_unit "some of their fields, as who decodes them has it" =
  Random.init 5;
  let any = List.init 300 (fun _ -> Codec.encode (Random_bson.document 3)) in
  let own = List.sort_uniq compare (List.concat_map (fun doc -> List.map fst (Bson.fields (Codec.decode doc))) any) in
  let filled n = List.init n (fun k -> ("f" ^ string_of_int k, Bson.Int k)) in
  let twice = Codec.encode (d [ ("a", Int 1); ("a", Int 2); ("b", Int 3); ("a", Int 4) ]) in
  let large = Codec.encode (d (("t", String (String.make 600_000 'x')) :: filled 3000)) in
  let docs = any @ [ twice; large; Codec.encode (d []); large; Codec.encode (d (filled 9000)) ] in
  with_documents docs (fun found ->
      let look fields =
        let all = Gathered.create () in
        check_eq "all" ~show:string_of_int ~expected:(List.length docs) ~got:(put ~by:(picking fields) all ~most:max_int ~bytes:max_int found);
        let array = Gathered.array all in
        check "the same bytes" (String.equal (elements (List.map (shown fields) found)) (text array));
        Gathered.give_back array
      in
      List.iter
        (fun names -> look (Only names); look (Without names))
        [ []; own; [ "a" ]; [ "b"; "a" ]; [ "a"; "b"; "none" ]; [ "t" ]; [ "f2999"; "t"; "f1" ]; [ "" ]; List.map fst (filled 64); List.map fst (filled 200) ])

let%test_unit "what is wrong with one is said, and nobody reads behind it" =
  Random.init 7;
  let whole = Codec.encode (d [ ("a", Int 1); ("b", String "text"); ("c", d [ ("a", Int 1) ]); ("d", Array [ Int 1; Int 2 ]); ("e", Float 2.) ]) in
  let broken _ =
    let bytes = Bytes.of_string whole in
    for _ = 0 to Random.int 3 do Bytes.set_uint8 bytes (Random.int (Bytes.length bytes)) (Random.int 256) done;
    Bytes.to_string bytes
  in
  let look (fields : Query.Projection.copied) raw =
    let all = Gathered.create () in
    let picked = try picking fields all [ raw ] ~most:1 ~bytes:max_int with _ -> 0 in
    check "all that can be read is there" (picked = 1 || match shown fields raw with _ -> false | exception _ -> true);
    Gathered.drop all
  in
  with_documents (List.init 5000 broken) (List.iter (fun raw -> look (Only [ "b"; "e" ]) raw; look (Without [ "b"; "e" ]) raw))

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
          check_eq "with their fields" ~show:string_of_int ~expected ~got:(put ~by:(picking (Only [ "t"; "u" ])) picked ~most ~bytes found);
          let none = Gathered.create () in
          let expected = if bytes < 10 then 1 else min most 10 in
          check_eq "without them" ~show:string_of_int ~expected ~got:(put ~by:(picking (Only [ "u" ])) none ~most ~bytes found);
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

let () = exit (run ())
