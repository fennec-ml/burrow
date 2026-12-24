(* Documents with others in a field of theirs, as a $lookup and an $unwind behind it make them in OCaml. *)
open Support
open Query

let fields = [ "a"; "b"; "found"; "a name of more than eight" ]

(* some have the field more than once, which nobody makes and somebody can send *)
let document () =
  let own = List.concat_map (fun name -> if Random.bool () then [] else [ (name, Random_bson.value 2) ]) fields in
  d (own @ if Random.int 10 = 0 then [ (Random_bson.pick fields, Random_bson.value 1) ] else [])

let%test_unit "it is what the stages make of them" =
  Random.init 3;
  with_table (fun txn table ->
      let docs = Array.init 200 (fun _ -> document ()) in
      Array.iteri (fun n doc -> L.put txn table (key n) (Codec.encode doc)) docs;
      let raws = Array.of_list (all txn table ()) in
      let joined = Joined.create () and odd = ref 0 and made = ref 0 in
      let one () = let n = Random.int (Array.length docs) in (docs.(n), raws.(n)) in
      for _ = 1 to 3000 do
        let name = Random_bson.pick fields and how : Joined.how = Random_bson.pick [ Joined.All; Each; Each_or_none ] in
        let row _ =
          let doc, raw = one () and found = List.init (Random.int (Random_bson.pick [ 2; 4; 30 ])) (fun _ -> one ()) in
          if Random.int 9 = 0 then (true, (Joined.Made (List.map (fun (doc, _) -> Codec.encode doc) found), List.map fst found))
          else
            let put v = Path.put [ name ] v doc and its = List.map fst found in
            let without = Projection.(apply (remove [ name ])) doc in
            let expected = match how with All -> [ put (Array its) ] | Each_or_none when its = [] -> [ without ] | Each | Each_or_none -> List.map put its in
            let times = List.length (List.filter (fun (field, _) -> field = name) (Bson.fields doc)) in
            (not (how = Each_or_none && its = [] && times > 1), (Joined.Found (raw, List.map snd found), expected))
        in
        let rows = List.init (Random.int 9) row in
        let can_be_made, rows = List.split rows in
        match Joined.put joined name how (List.map fst rows) with
        | Odd n ->
          incr odd;
          check "it is the first that OCaml has to make" (List.find_index not can_be_made = Some n)
        | Rows raws ->
          incr made;
          check "all can be made" (List.for_all Fun.id can_be_made);
          let show docs = String.concat "\n" (List.map (fun doc -> Bson.to_string (Codec.decode doc)) docs) in
          let expected = List.map Codec.encode (List.concat_map snd rows) and got = List.map Raw.document raws in
          if expected <> got then fail (Printf.sprintf "%s\nexpected:\n%s\ngot:\n%s" name (show expected) (show got))
      done;
      Joined.close joined;
      check (Printf.sprintf "both: %d and %d" !made !odd) (!made > 2000 && !odd > 5))

let%test_unit "a damaged one is left to who can say what is wrong with it" =
  with_table (fun txn table ->
      let good = Codec.encode (d [ ("_id", Bson.Int 1); ("text", Bson.String "abc") ]) in
      let damaged = Bytes.of_string good in
      Bytes.set_uint8 damaged 13 99;
      L.put txn table (key 0) good;
      L.put txn table (key 1) (Bytes.to_string damaged);
      match all txn table () with
      | [ good; damaged ] ->
        let joined = Joined.create () in
        check "the second" (Joined.put joined "x" All [ Found (good, [ good ]); Found (damaged, [ good ]) ] = Odd 1);
        Joined.close joined
      | _ -> fail "there are two")
