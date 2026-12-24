(* Documents that are nested more deeply than any can be, as in a file that is damaged, and selectors and paths that are as deep as they
   may be. C has the stack of its thread for them, and that of a domain is small. *)
open Support

let int32 = By_hand.int32

(* So many levels: {a: {a: ...}}, or {a: [[...]]} where the elements are documents or arrays, whatever they are called. *)
let nested ~kind n =
  let level k = int32 (5 + (8 * (n - k))) ^ (if k = 0 then "\004" else kind) ^ if kind = "\003" then "a\000" else "0\000" in
  let bytes = Bytes.of_string (String.concat "" (List.init n level) ^ int32 5 ^ String.make (n + 1) '\000') in
  if n > 0 then Bytes.blit_string (kind ^ "a") 0 bytes 4 2;
  Bytes.to_string bytes

let depths = [ 0; 1; 50; 100; 179; 198; 199; 200; 201; 5000; 100_000 ]
let of_documents = List.map (nested ~kind:"\003") depths
let of_arrays = List.map (nested ~kind:"\004") depths

(* None if it is too deep for an answer *)
let answer f = match f () with v -> Some v | exception Query.Refused.Refused (15, _) -> None

(* [f] is given all of them, each with what Codec makes of it *)
let with_deep_ones f =
  let run () =
    with_table (fun txn table ->
        List.iteri (fun n bytes -> L.put txn table (key n) bytes) (of_documents @ of_arrays);
        f txn table (List.map (fun raw -> (raw, answer (fun () -> Codec.decode (Raw.document raw)))) (all txn table ())))
  in
  Domain.join (Domain.spawn run)

let%test_unit "documents of too many levels are decoded, or refused" =
  with_deep_ones (fun _ _ docs ->
      check_eq "so many can be" ~show:string_of_int ~expected:16 ~got:(List.length (List.filter (fun (_, doc) -> Option.is_some doc) docs));
      let one (raw, doc) =
        check "all of it" (answer (fun () -> Raw.decode raw) = doc);
        check "a field" (answer (fun () -> Raw.decode ~only:[ "a" ] raw) = doc);
        same "a field that is not there" ~expected:(d []) ~got:(Raw.decode ~only:[ "b" ] raw)
      in
      List.iter one docs)

let rec wrap n f v = if n = 0 then v else wrap (n - 1) f (f v)
let path name n = String.concat "." ("a" :: List.init (n - 1) (fun _ -> name))
let on_a v = d [ ("a", v) ]
let one = Bson.int 1

let%test_unit "selectors as deep as they may be" =
  with_deep_ones (fun txn table docs ->
      let ask selector =
        let m = Query.Matcher.compile selector in
        let found = List.map (fun (r : Raw.t) -> (Raw.key r, r.sure)) (all txn table ~test:(Raw.test m) ()) in
        let one (raw, doc) =
          match (doc, List.assoc_opt (Raw.key raw) found) with
          | None, _ | _, Some false -> ()
          | Some doc, answer -> check (String.sub (show selector ^ String.make 100 ' ') 0 100) (Query.Matcher.matches m doc = Option.is_some answer)
        in
        List.iter one docs
      in
      let deep n = wrap n on_a (d []) and deep_array n = wrap n (fun v -> Bson.Array [ v ]) (Bson.Array []) and exists = d [ ("$exists", Bson.bool true) ] in
      List.iter (fun n -> List.iter ask [ on_a (deep n); on_a (d [ ("$gt", deep n) ]); on_a (deep_array n); on_a (d [ ("$in", Array [ deep n; one ]) ]) ]) [ 0; 49; 150; 197 ];
      List.iter (fun n -> List.iter (fun name -> ask (d [ (path name n, exists) ])) [ "a"; "0" ]) [ 1; 50; 99; 101; 180 ];
      List.iter (fun n -> ask (wrap n (fun s -> d [ ("$or", Array [ s; d [ ("b", one) ] ]) ]) (on_a exists))) [ 1; 40; 97 ];
      List.iter (fun n -> List.iter (fun op -> ask (on_a (wrap n (fun s -> d [ (op, s) ]) exists))) [ "$not"; "$elemMatch" ]) [ 1; 90; 190 ])

let%test_unit "orders, groups and entries of too many levels are left to OCaml" =
  with_deep_ones (fun txn table docs ->
      let raws = List.map fst docs in
      let scanned f = let scan = Scan.open_ txn ~records:table (how Never) ~at_once:64 [ { (records table [ everything ]) with certain = true } ] in f scan; Scan.close scan in
      let by field =
        let name = Bson.str ("$" ^ field) and sort = Sort.create ~skip:0 ~limit:max_int and filling = Filling.create () in
        let spec = d [ (field, one) ] in
        scanned (fun scan ->
            let left = Sort.take sort scan None (Query.Sorter.compile spec) in
            check_eq "sorted, or given back" ~show:string_of_int ~expected:(List.length raws) ~got:(Sort.taken sort + List.length left));
        Sort.close sort;
        scanned (fun scan ->
            let left = Filling.take filling scan (Query.Key.spec ~name:"i" spec) Own in
            check "entries, or given back" (Filling.count filling + List.length left >= List.length raws));
        let pipeline = Query.Aggregate.compile [ d [ ("$group", d [ ("_id", name); ("most", d [ ("$max", name) ]) ]) ] ] in
        let grouping, _ = Option.get (Query.Aggregate.grouping pipeline) in
        let compare_all asked expected got =
          let calculated raw =
            let t = Calculate.begin_ ~matches:(fun _ -> true) asked in
            Fun.protect ~finally:(fun () -> Calculate.close t) (fun () -> Calculate.give t [ raw ]; List.of_seq (got t))
          in
          let one (raw, doc) =
            match (doc, answer (fun () -> calculated raw)) with
            | Some doc, Some got -> same ("grouped by " ^ field) ~expected:(Array (expected doc)) ~got:(Array got)
            | Some _, None -> fail "it is not too deep"
            (* without the document around it, what is there can be no deeper than is allowed *)
            | None, _ -> ()
          in
          List.iter one docs
        in
        Option.iter
          (fun (asked, outputs) -> compare_all asked (fun doc -> Query.Aggregate.run pipeline (Seq.return doc)) (fun t -> Calculate.groups t grouping outputs))
          (Query.Calculation.of_grouping grouping);
        let path = Query.Path.parse field in
        Option.iter (fun asked -> compare_all asked (fun doc -> Query.Distinct.values path (Seq.return doc)) Calculate.values) (Query.Calculation.of_values path)
      in
      List.iter by [ "a"; path "a" 100; path "a" 199; path "0" 60 ])
