(* The query engine answers what MongoDB answers. *)
open Burrow_core

(* texts in the order of a language, and those that are the same to it together *)
let in_order question =
  let collation = Option.get (Query.Collation.of_bson (Answers.field question "collation")) in
  let texts = List.filter_map (function Bson.String text -> Some (collation.key text, text) | _ -> None) (Option.get (Bson.get_list question "texts")) in
  let together (key, text) = function
    | (key', same) :: others when String.equal key key' -> (key, text :: same) :: others
    | others -> (key, [ text ]) :: others
  in
  let in_order = List.stable_sort (fun (a, _) (b, _) -> String.compare a b) texts in
  Bson.array (List.map (fun (_, same) -> Bson.array (List.map Bson.str same)) (List.fold_right together in_order []))

let () =
  Burrow_system.install ();
  let topics = Answers.topics @ [ ("the orders of the languages", fun () -> Answers.ask "languages" in_order) ] in
  List.iter (fun (what, rows) -> Hunt_unit.test_unit what (fun () -> Option.iter Hunt_unit.fail (Answers.differences (rows ())))) topics;
  exit (Hunt_unit.run ())
