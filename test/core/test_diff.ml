open Burrow_core
open Query

let doc keys =
  Bson.doc (List.fold_left (fun fields n -> let name = string_of_int (n mod 8) in if List.mem_assoc name fields then fields else (name, Bson.int n) :: fields) [] keys)

let sorted d = List.sort compare (Bson.fields d)

let%prop "what one tells, the other applies" = fun (before : int list) (after : int list) ->
  let old_doc = doc before and new_doc = doc after in
  let updated, removed = Diff.diff_fields ~old_doc ~new_doc in
  sorted (Diff.merge_doc old_doc ~updated ~removed) = sorted new_doc

let%prop "nothing changed, nothing told" = fun (keys : int list) -> Diff.diff_fields ~old_doc:(doc keys) ~new_doc:(doc keys) = ([], [])

let%test "a kind of number is a change, the id is not" =
  let old_doc = Bson.doc [ ("_id", Int 1); ("n", Int 1) ] and new_doc = Bson.doc [ ("_id", Int 2); ("n", Float 1.) ] in
  Diff.diff_fields ~old_doc ~new_doc = ([ ("n", Bson.Float 1.) ], [])

let () = exit (Hunt_unit.run ())
