(* https://snowballstem.org/algorithms/german/stemmer.html, as it was before 2023: without the variant that reads ae, oe and ue as umlauts *)

open Word

let vowels = set "aeiouyäöü"
let before_s = set "bdfghklmnrt"
let before_st = set "bdfghklmnt"

let regions word =
  if letters word < 3 then (String.length word, String.length word)
  else
    let r1, r2 = regions vowels word in
    (Int.max r1 (next word (next word (next word 0))), r2)

let first = table [ ("em ern er", `Cut); ("e en es", `Nis); ("s", `S) ]

let step_1 r1 word =
  match ending first word with
  | Some (at, `Cut) when at >= r1 -> upto word at
  | Some (at, `Nis) when at >= r1 -> if ends word "niss" at then upto word (at - 1) else upto word at
  | Some (at, `S) when at >= r1 && before before_s word at -> upto word at
  | _ -> word

let second = table [ ("en er est", `Cut); ("st", `St) ]

let step_2 r1 word =
  match ending second word with
  | Some (at, `Cut) when at >= r1 -> upto word at
  | Some (at, `St) when at >= r1 && before before_st word at && letters (upto word at) > 3 -> upto word at
  | _ -> word

let third = table [ ("end ung", `Ung); ("ig ik isch", `Ig); ("lich heit", `Lich); ("keit", `Keit) ]
let before_keit = table [ ("lich ig", ()) ]
let cut_if condition word at = if condition then upto word at else word

let step_3 r1 r2 word =
  match ending third word with
  | Some (at, action) when at >= r2 -> (
      let short = upto word at in
      match action with
      | `Ung -> cut_if (ends short "ig" at && at - 2 >= r2 && not (ends short "e" (at - 2))) short (at - 2)
      | `Ig -> cut_if (not (ends short "e" at)) word at
      | `Lich -> cut_if ((ends short "er" at || ends short "en" at) && at - 2 >= r1) short (at - 2)
      | `Keit -> ( match ending before_keit short with Some (at, ()) when at >= r2 -> upto short at | _ -> short))
  | _ -> word

let without_sharp_s = replace [ ("ß", "ss") ]
let without_umlauts = replace [ ("ä", "a"); ("ö", "o"); ("ü", "u") ]
let mark = consonants ~between:"uy" vowels
let unmark = vowels_again "UY"

let stem word =
  let word = mark (without_sharp_s word) in
  let r1, r2 = regions word in
  step_1 r1 word |> step_2 r1 |> step_3 r1 r2 |> unmark |> without_umlauts
