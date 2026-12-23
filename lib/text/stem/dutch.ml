(* https://snowballstem.org/algorithms/dutch/stemmer.html, by Martin Porter: since 2024 it is called dutch_porter there *)

open Word

let vowels = set "aeiouyè"
let vowels_i = set "aeiouyèI"
let vowels_j = set "aeiouyèj"

let regions word =
  let r1, r2 = regions vowels word in
  (Int.max 3 r1, r2)

let undouble word = if List.exists (fun pair -> ends word pair (String.length word)) [ "kk"; "dd"; "tt" ] then without_last word else word

(* Whether an e was cut, and the word without it. *)
let e_ending r1 word =
  let at = String.length word - 1 in
  if ends word "e" (at + 1) && at >= r1 && other_before vowels word at then (true, undouble (upto word at)) else (false, word)

let en_ending r1 word at = if at >= r1 && other_before vowels word at && not (ends word "gem" at) then undouble (upto word at) else word
let first = table [ ("heden", `Heid); ("en ene", `En); ("s se", `S) ]

let step_1 r1 word =
  match ending first word with
  | Some (at, `Heid) -> if at >= r1 then upto word at ^ "heid" else word
  | Some (at, `En) -> en_ending r1 word at
  | Some (at, `S) when at >= r1 && other_before vowels_j word at -> upto word at
  | _ -> word

let step_3a r1 r2 word =
  let at = String.length word - 4 in
  if ends word "heid" (at + 4) && at >= r2 && not (ends word "c" at) then
    let word = upto word at in
    if ends word "en" at then en_ending r1 word (at - 2) else word
  else word

let third = table [ ("end ing", `Ing); ("ig", `Ig); ("lijk", `Lijk); ("baar", `Baar); ("bar", `Bar) ]

let step_3b r1 r2 e_found word =
  match ending third word with
  | Some (at, action) when at >= r2 -> (
      let short = upto word at in
      match action with
      | `Ing -> if ends short "ig" at && at - 2 >= r2 && not (ends short "e" (at - 2)) then upto short (at - 2) else undouble short
      | `Ig -> if ends word "e" at then word else short
      | `Lijk -> snd (e_ending r1 short)
      | `Baar -> short
      | `Bar -> if e_found then short else word)
  | _ -> word

(* A double vowel between consonants becomes a single one. *)
let step_4 word =
  let length = String.length word in
  if other_before vowels_i word length then
    let at = previous word length in
    if List.exists (fun pair -> ends word pair at) [ "aa"; "ee"; "oo"; "uu" ] && other_before vowels word (at - 2) then upto word (at - 1) ^ from word at
    else word
  else word

let without_accents =
  replace [ ("ä", "a"); ("á", "a"); ("ë", "e"); ("é", "e"); ("ï", "i"); ("í", "i"); ("ö", "o"); ("ó", "o"); ("ü", "u"); ("ú", "u") ]

let mark = consonants ~first:"y" ~between:"i" ~after:"y" vowels
let unmark = vowels_again "IY"

let stem word =
  let word = mark (without_accents word) in
  let r1, r2 = regions word in
  let e_found, word = step_1 r1 word |> e_ending r1 in
  step_3a r1 r2 word |> step_3b r1 r2 e_found |> step_4 |> unmark
