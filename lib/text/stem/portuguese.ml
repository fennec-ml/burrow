(* https://snowballstem.org/algorithms/portuguese/stemmer.html; ã and õ count as a vowel and a consonant, written a~ and o~ *)

open Word

let vowels = set "aeiouáéíóúâêô"

let suffixes =
  table
    [ ("eza ezas ico ica icos icas ismo ismos ável ível ista istas oso osa osos osas amento amentos imento imentos adora ador aça~o adoras adores aço~es \
        ante antes ância", `Cut);
      ("logía logías", `By "log"); ("ución uciones", `By "u"); ("ência ências", `By "ente"); ("amente", `Amente); ("mente", `Mente); ("idade idades", `Idade);
      ("iva ivo ivas ivos", `At); ("ira iras", `Ir) ]

let before_amente = table [ ("iv", `Iv); ("os ic ad", `Cut) ]
let before_mente = table [ ("ante avel ível", ()) ]
let before_idade = table [ ("abil ic iv", ()) ]
let at = table [ ("at", ()) ]

(* The word without one more ending if that lies in R2. *)
let cut r2 endings word = match ending endings word with Some (at, _) when at >= r2 -> upto word at | _ -> word

let amente r2 word =
  match ending before_amente word with
  | Some (place, `Iv) when place >= r2 -> cut r2 at (upto word place)
  | Some (place, `Cut) when place >= r2 -> upto word place
  | _ -> word

let standard_suffix rv r1 r2 word =
  match ending suffixes word with
  | None -> None
  | Some (place, action) -> (
      let short = upto word place in
      let inside region result = if place >= region then Some result else None in
      match action with
      | `Cut -> inside r2 short
      | `By text -> inside r2 (short ^ text)
      | `Amente -> inside r1 (amente r2 short)
      | `Mente -> inside r2 (cut r2 before_mente short)
      | `Idade -> inside r2 (cut r2 before_idade short)
      | `At -> inside r2 (cut r2 at short)
      | `Ir -> if ends word "e" place then inside rv (short ^ "ir") else None)

let verbs =
  table
    [ ("ada ida ia aria eria iria ará ara erá era irá ava asse esse isse aste este iste ei arei erei irei am iam ariam eriam iriam aram eram iram avam em arem \
        erem irem assem essem issem ado ido ando endo indo ara~o era~o ira~o ar er ir as adas idas ias arias erias irias arás aras erás eras irás avas es ardes \
        erdes irdes ares eres ires asses esses isses astes estes istes is ais eis íeis aríeis eríeis iríeis áreis areis éreis ereis íreis ireis ásseis ésseis \
        ísseis áveis ados idos ámos amos íamos aríamos eríamos iríamos áramos éramos íramos ávamos emos aremos eremos iremos ássemos êssemos íssemos imos armos \
        ermos irmos eu iu ou ira iras", ()) ]

let verb_suffix rv word = match ending ~from:rv verbs word with Some (at, ()) -> Some (upto word at) | None -> None

let cut_ci rv word =
  let at = String.length word - 1 in
  if ends word "ci" (at + 1) && at >= rv then upto word at else word

let residues = table [ ("os a i o á í ó", ()) ]
let residual_suffix rv word = match ending residues word with Some (at, ()) when at >= rv -> upto word at | _ -> word
let last = table [ ("e é ê", `Cut); ("ç", `C) ]

let residual_form rv word =
  match ending last word with
  | Some (at, `Cut) when at >= rv ->
      let short = upto word at in
      if (ends short "gu" at || ends short "ci" at) && at - 1 >= rv then upto short (at - 1) else short
  | Some (at, `C) -> upto word at ^ "c"
  | _ -> word

let tildes_apart = replace [ ("ã", "a~"); ("õ", "o~") ]
let tildes_above = replace [ ("a~", "ã"); ("o~", "õ") ]

let stem word =
  let word = tildes_apart word in
  let rv = romance_region vowels word and r1, r2 = regions vowels word in
  let word =
    match match standard_suffix rv r1 r2 word with Some word -> Some word | None -> verb_suffix rv word with
    | Some word -> cut_ci rv word
    | None -> residual_suffix rv word
  in
  tildes_above (residual_form rv word)
