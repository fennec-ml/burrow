(* https://snowballstem.org/algorithms/danish/stemmer.html *)

open Word

let vowels = set "aeiouyæåø"
let before_s = set "abcdfghjklmnoprtvyzå"

let main =
  table
    [ ("hed ethed ered e erede ende erende ene erne ere en heden eren er heder erer heds es endes erendes enes ernes eres ens hedens erens ers ets erets et eret", `Cut); ("s", `S) ]

let main_suffix r1 word =
  match ending ~from:r1 main word with
  | Some (at, `Cut) -> upto word at
  | Some (at, `S) when before before_s word at -> upto word at
  | _ -> word

let pairs = table [ ("gd dt gt kt", ()) ]
let consonant_pair r1 word = if ending ~from:r1 pairs word <> None then without_last word else word
let others = table [ ("ig lig elig els", `Cut); ("løst", `Loes) ]

let other_suffix r1 word =
  let length = String.length word in
  let word = if ends word "igst" length then upto word (length - 2) else word in
  match ending ~from:r1 others word with
  | Some (at, `Cut) -> consonant_pair r1 (upto word at)
  | Some (at, `Loes) -> upto word at ^ "løs"
  | None -> word

let undouble r1 word =
  let last = previous word (String.length word) in
  if last >= r1 && other_before vowels word (String.length word) && ends word (from word last) last then upto word last else word

let stem word =
  let r1 = late_region vowels word in
  if word = "" then word else main_suffix r1 word |> consonant_pair r1 |> other_suffix r1 |> undouble r1
