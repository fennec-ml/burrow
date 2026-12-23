(* https://snowballstem.org/algorithms/norwegian/stemmer.html *)

open Word

let vowels = set "aeiouyæåø"
let before_s = set "bcdfghjlmnoprtvyz"

let main =
  table
    [ ("a e ede ande ende ane ene hetene en heten ar er heter as es edes endes enes hetenes ens hetens ers ets et het ast", `Cut); ("s", `S);
      ("erte ert", `Er) ]

let main_suffix r1 word =
  match ending ~from:r1 main word with
  | Some (at, `Cut) -> upto word at
  | Some (at, `Er) -> upto word at ^ "er"
  | Some (at, `S) when before before_s word at || (ends word "k" at && other_before vowels word (at - 1)) -> upto word at
  | _ -> word

let pairs = table [ ("dt vt", ()) ]
let consonant_pair r1 word = if ending ~from:r1 pairs word <> None then without_last word else word
let others = table [ ("leg eleg ig eig lig elig els lov elov slov hetslov", ()) ]
let other_suffix r1 word = match ending ~from:r1 others word with Some (at, ()) -> upto word at | None -> word

let stem word =
  let r1 = late_region vowels word in
  main_suffix r1 word |> consonant_pair r1 |> other_suffix r1
