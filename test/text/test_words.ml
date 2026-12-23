(* Words are cut, folded and known by their stems as a mongod has them, and searches are understood alike. *)
open Burrow_core
open Hunt_unit

let () = Burrow_text.install ()
let index = Query.Text_index.make [ ("a", Bson.str "text") ] ~options:[]
let explained asked = (index.search (Query.Text_index.asked asked)).explained ()

(* the questions of a file, each with the answer below it *)
let questions file =
  let lines = String.split_on_char '\n' (In_channel.with_open_bin file In_channel.input_all) in
  let rec go = function
    | question :: answer :: rest when String.starts_with ~prefix:"=> " answer -> (question, String.sub answer 3 (String.length answer - 3)) :: go rest
    | _ :: rest -> go rest
    | [] -> []
  in
  go lines

let%test_unit "the stem of each word" =
  let check (question, answer) =
    let at = String.index question ':' in
    let language = Bson.str (String.sub question 0 at) in
    let words = String.split_on_char ' ' (String.sub question (at + 2) (String.length question - at - 2)) in
    let stem word =
      match Bson.get_list (explained (Bson.doc [ ("$search", Bson.str word); ("$language", language) ])) "terms" with
      | Some [ String stem ] -> stem
      | _ -> "-"
    in
    check_eq question ~expected:answer ~got:(String.concat " " (List.map stem words))
  in
  List.iter check (questions "words.txt")

let%test_unit "what a search asks for" =
  let check (question, answer) = check_eq question ~expected:answer ~got:(Ejson.to_relaxed_string (explained (Ejson.of_string question))) in
  List.iter check (questions "searches.txt")

let () = exit (run ())
