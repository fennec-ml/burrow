(* https://snowballstem.org/algorithms/swedish/stemmer.html *)

open Word

let vowels = set "aeiouyäåö"
let before_s = set "bcdfghjklmnoprtvy"

let main =
  table
    [ ("a arna erna heterna orna ad e ade ande arne are aste en anden aren heten ern ar er heter or as arnas ernas ornas es ades andes ens arens hetens \
        erns at andet het ast", `Cut); ("s", `S) ]

let main_suffix r1 word =
  match ending ~from:r1 main word with
  | Some (at, `Cut) -> upto word at
  | Some (at, `S) when before before_s word at -> upto word at
  | _ -> word

let pairs = table [ ("dd gd nn dt gt kt tt", ()) ]
let consonant_pair r1 word = if ending ~from:r1 pairs word <> None then without_last word else word
let others = table [ ("lig ig els", ""); ("löst", "lös"); ("fullt", "full") ]
let other_suffix r1 word = match ending ~from:r1 others word with Some (at, by) -> upto word at ^ by | None -> word

let stem word =
  let r1 = late_region vowels word in
  main_suffix r1 word |> consonant_pair r1 |> other_suffix r1
