open Burrow_core

(* letters that stand for themselves, and such that do not, in runs of any length *)
let text (kinds : int list) =
  let parts = [| "a"; "den 7 "; "\""; "\\"; "\n"; "\r"; "\t"; "\b"; "\012"; "\000"; "\031"; "\127"; "ü"; "🦊"; "/" |] in
  String.concat "" (List.map (fun n -> parts.((n land max_int) mod Array.length parts)) kinds)

let written = function
  | '"' -> {|\"|} | '\\' -> {|\\|} | '\n' -> {|\n|} | '\r' -> {|\r|} | '\t' -> {|\t|} | '\b' -> {|\b|} | '\012' -> {|\f|}
  | '\000' .. '\031' as c -> Printf.sprintf {|\u%04x|} (Char.code c)
  | c -> String.make 1 c

let%prop "a text is written as its letters are, one after the other, and comes back" = fun (kinds : int list) ->
  let s = text kinds in
  let json = Json.to_string (String s) in
  json = "\"" ^ String.concat "" (List.map written (List.of_seq (String.to_seq s))) ^ "\"" && Json.parse json = String s

let%test "what is read of a text, and where one is wrong" =
  let why s = match Json.parse s with _ -> "" | exception Json.Parse_error why -> why in
  Json.parse {|["", "den", "\u00e4b\/c \ud83e\udd8a.", "a\n"]|} = List [ String ""; String "den"; String "äb/c 🦊."; String "a\n" ]
  && why {|"den|} = "unterminated string at 4, where the text ends"
  && why {|"d\"en|} = "unterminated string at 6, where the text ends"
  && why "\"de\nn\"" = "control character at 4"
  && why {|"de\xn"|} = "bad escape at 5"
