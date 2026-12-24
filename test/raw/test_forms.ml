(* Whoever calculates takes the values of a field in every form that a source can give them in, and the answer is the same: see batch.h. *)
open Support

external recode : Query.Path.t array -> int -> Raw.t list -> int list -> bool -> int -> Burrow_raw.Source.t = "burrow_test_recode_all" "burrow_test_recode"
external close : Burrow_raw.Source.t -> int array = "burrow_test_recode_close"

let names = [| "one for all"; "slots"; "codes"; "doubles"; "whole numbers" |]
let given = Array.make 5 0

(* Often the documents came in the order of one field, so that many of a group follow each other. *)
let documents n =
  let docs = Random_rows.documents n and by = Random_bson.pick [ "a"; "b"; "c" ] in
  if Random.int 3 > 0 then docs else List.stable_sort (fun a b -> Option.compare Bson.compare (Query.Path.get a by) (Query.Path.get b by)) docs

let%test_unit "every form of every field, for conditions and groups" =
  Random.init 17;
  let in_c = ref 0 and asked = ref 0 and passed = ref 0 in
  with_table (fun txn table ->
      for round = 1 to 400 do
        let docs = documents (if round mod 4 = 0 then 3000 else 1 + Random.int 60) in
        L.clear txn table;
        List.iteri (fun n doc -> L.put txn table (key n) (Codec.encode doc)) docs;
        let raws = all txn table () in
        for _ = 1 to 6 do
          let vars = vars (if Random.bool () then None else Random_bson.pick collations) in
          let collation = vars.collation in
          let selector = if Random.int 4 = 0 then d [] else Random_rows.selector docs and stage = Random_rows.group () in
          let m = Query.Matcher.compile ~vars selector in
          let pipeline = Query.Aggregate.compile ~vars [ stage ] in
          let by = fst (Option.get (Query.Aggregate.grouping pipeline)) in
          (* some do not count, whatever the test says, and some that pass it are known to *)
          let flags = List.map (fun doc -> if Random.int 9 = 0 then 0 else if Random.int 3 = 0 && Query.Matcher.matches m doc then 3 else 1) docs in
          let matching = List.concat (List.map2 (fun doc flags -> if flags land 1 = 1 && Query.Matcher.matches m doc then [ doc ] else []) docs flags) in
          let compiled, outputs = Option.get (Query.Calculation.of_grouping ?collation ~test:(Raw.test m) by) in
          let source = recode compiled.fields compiled.deciding raws flags (Random.bool ()) round in
          let t = Calculate.begin_ ?collation ~matches:(fun raw -> Query.Matcher.matches m (Raw.decode raw)) compiled in
          incr asked;
          if Calculate.read t source then begin
            incr in_c;
            passed := !passed + Calculate.arrived t;
            check_eq "they counted" ~show:string_of_int ~equal:( = ) ~expected:(List.length matching) ~got:(Calculate.arrived t);
            let what = show selector ^ " " ^ show stage in
            same what ~expected:(Array (Query.Aggregate.run pipeline (List.to_seq matching))) ~got:(Array (List.of_seq (Calculate.groups t by outputs)))
          end;
          Calculate.close t;
          Array.iteri (fun form n -> given.(form) <- given.(form) + n) (close source)
        done
      done);
  let how_often = String.concat ", " (List.mapi (fun form name -> Printf.sprintf "%s %d" name given.(form)) (Array.to_list names)) in
  check (Printf.sprintf "C did %d of %d, for %d documents, from %s" !in_c !asked !passed how_often) (2 * !in_c > !asked && !passed > 50_000 && Array.for_all (fun n -> n > 2000) given)
