(* What lies beside a document, see Query.Scored: where it lies, and what it was sorted by. *)
open Support

let after part text at = String.length text >= at + String.length part && String.sub text at (String.length part) = part

(* Without these parts, and with nothing of an id but that there is one: a mongod numbers what this collection has by its _id. *)
let alike answer =
  let b = Buffer.create (String.length answer) in
  let left_out = [ "Failed to determine whether query system can provide a DISTINCT_SCAN grouping :: caused by :: "; "Invalid $project :: caused by :: " ] in
  let ids = [ ({|"$recordId":{"$numberLong":|}, "}"); ({|"$recordId":{"$binary":|}, "}}") ] in
  let rec behind part at = if after part answer at then at + String.length part else behind part (at + 1) in
  let rec go at =
    if at < String.length answer then
      match (List.find_opt (fun part -> after part answer at) left_out, List.find_opt (fun (first, _) -> after first answer at) ids) with
      | Some part, _ -> go (at + String.length part)
      | None, Some (_, last) -> Buffer.add_string b "an id"; go (behind last at)
      | None, None -> Buffer.add_char b answer.[at]; go (at + 1)
  in
  go 0;
  Buffer.contents b

let%test_unit "as a real mongod answers" = as_recorded ~alike "records"

let%test_unit "an id is the same wherever the document is found, and another one has another" =
  with_client (fun _ run ->
      ignore (run [ ("insert", s "c"); ("documents", l (List.init 50 (fun n -> d [ ("_id", i n); ("n", i (n mod 7)) ]))) ]);
      ignore (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("n", i 1) ]); ("name", s "n") ] ]) ]);
      let ids more = List.map (fun doc -> (get "_id" doc, get "$recordId" doc)) (batch (run ([ ("find", s "c"); ("showRecordId", yes) ] @ more))) in
      let sorted = List.sort (fun (x, _) (y, _) -> Bson.compare x y) and all = ids [] in
      assert (List.length (List.sort_uniq Bson.compare (List.map snd all)) = 50);
      assert (sorted (ids [ ("sort", d [ ("n", i 1) ]) ]) = all);
      let by_index = ids [ ("filter", d [ ("n", i 3) ]) ] in
      assert (by_index <> [] && List.for_all (fun it -> List.mem it all) by_index))
