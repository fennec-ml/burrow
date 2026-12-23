(* Words are cut, folded and known by their stems as a mongod has them, and searches are understood alike. *)
open Burrow_core
open Burrow_text
open Hunt_unit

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
    let language = Option.get (Language.of_name (String.sub question 0 at)) in
    let words = String.split_on_char ' ' (String.sub question (at + 2) (String.length question - at - 2)) in
    let mine word = if Language.leaves_out language word then "-" else Language.stem language word in
    check_eq question ~expected:answer ~got:(String.concat " " (List.map mine words))
  in
  List.iter check (questions "words.txt")

let%test_unit "what a search asks for" =
  let check (question, answer) =
    let part name = Json.member name (Json.parse question) in
    let truth name = part name = Some (Json.Bool true) in
    let language = Option.get (Language.of_name (match part "$language" with Some (String name) -> name | _ -> "english")) in
    let text = match part "$search" with Some (String text) -> text | _ -> "" in
    let search = Search.make ~case:(truth "$caseSensitive") ~diacritics:(truth "$diacriticSensitive") ~language text in
    let strings l = Json.List (List.map (fun s -> Json.String s) l) in
    let phrases l = strings (List.map (fun (p : Search.phrase) -> p.text) l) in
    let mine =
      Json.Obj
        [ ("terms", strings (Option.value search.exact ~default:search.terms));
          ("negatedTerms", strings search.not_terms);
          ("phrases", phrases search.phrases);
          ("negatedPhrases", phrases search.not_phrases) ]
    in
    check_eq question ~expected:answer ~got:(Json.to_string mine)
  in
  List.iter check (questions "searches.txt")

let () = exit (run ())
