(* https://snowballstem.org/algorithms/spanish/stemmer.html *)

open Word

let vowels = set "aeiouáéíóúü"
let pronouns = table [ ("me se sela selo selas selos la le lo las les los nos", ()) ]
let before_pronoun = table [ ("iéndo", `By "iendo"); ("ándo", `By "ando"); ("ár", `By "ar"); ("ér", `By "er"); ("ír", `By "ir"); ("ando iendo ar er ir", `Cut); ("yendo", `U) ]

let attached_pronoun rv word =
  match ending pronouns word with
  | None -> word
  | Some (pronoun, ()) -> (
      let short = upto word pronoun in
      match ending before_pronoun short with
      | Some (at, `By text) when at >= rv -> upto word at ^ text
      | Some (at, `Cut) when at >= rv -> short
      | Some (at, `U) when at >= rv && ends word "u" at -> short
      | _ -> word)

let suffixes =
  table
    [ ("anza anzas ico ica icos icas ismo ismos able ables ible ibles ista istas oso osa osos osas amiento amientos imiento imientos", `Cut);
      ("adora ador ación adoras adores aciones ante antes ancia ancias", `Ic); ("logía logías", `By "log"); ("ución uciones", `By "u");
      ("encia encias", `By "ente"); ("amente", `Amente); ("mente", `Mente); ("idad idades", `Idad); ("iva ivo ivas ivos", `At) ]

let before_amente = table [ ("iv", `Iv); ("os ic ad", `Cut) ]
let before_mente = table [ ("ante able ible", ()) ]
let before_idad = table [ ("abil ic iv", ()) ]

(* The word without one more ending if that lies in R2. *)
let cut r2 endings word = match ending endings word with Some (at, _) when at >= r2 -> upto word at | _ -> word
let ic = table [ ("ic", ()) ]
let at = table [ ("at", ()) ]

let amente r2 word =
  match ending before_amente word with Some (place, `Iv) when place >= r2 -> cut r2 at (upto word place) | Some (place, `Cut) when place >= r2 -> upto word place | _ -> word

let standard_suffix r1 r2 word =
  match ending suffixes word with
  | None -> None
  | Some (place, action) -> (
      let short = upto word place in
      let inside region result = if place >= region then Some result else None in
      match action with
      | `Cut -> inside r2 short
      | `Ic -> inside r2 (cut r2 ic short)
      | `By text -> inside r2 (short ^ text)
      | `Amente -> inside r1 (amente r2 short)
      | `Mente -> inside r2 (cut r2 before_mente short)
      | `Idad -> inside r2 (cut r2 before_idad short)
      | `At -> inside r2 (cut r2 at short))

let y_verbs = table [ ("ya ye yan yen yeron yendo yo yó yas yes yais yamos", ()) ]
let y_verb_suffix rv word = match ending ~from:rv y_verbs word with Some (at, ()) when ends word "u" at -> Some (upto word at) | _ -> None

let verbs =
  table
    [ ("en es éis emos", `Gu);
      ("arían arías arán arás aríais aría aréis aríamos aremos ará aré erían erías erán erás eríais ería eréis eríamos eremos erá eré irían irías irán irás \
        iríais iría iréis iríamos iremos irá iré aba ada ida ía ara iera ad ed id ase iese aste iste an aban ían aran ieran asen iesen aron ieron ado ido ando \
        iendo ió ar er ir as abas adas idas ías aras ieras ases ieses ís áis abais íais arais ierais aseis ieseis asteis isteis ados idos amos ábamos \
        íamos imos áramos iéramos iésemos ásemos", `Cut) ]

let verb_suffix rv word =
  match ending ~from:rv verbs word with
  | Some (at, `Gu) when ends word "gu" at -> upto word (at - 1)
  | Some (at, _) -> upto word at
  | None -> word

let residues = table [ ("os a o á í ó", `Cut); ("e é", `Gu) ]

let residual_suffix rv word =
  match ending residues word with
  | Some (at, `Gu) when at >= rv && at - 1 >= rv && ends word "gu" at -> upto word (at - 1)
  | Some (at, _) when at >= rv -> upto word at
  | _ -> word

let without_accents = replace [ ("á", "a"); ("é", "e"); ("í", "i"); ("ó", "o"); ("ú", "u") ]

let stem word =
  let rv = romance_region vowels word and r1, r2 = regions vowels word in
  let word = attached_pronoun rv word in
  let word =
    match standard_suffix r1 r2 word with
    | Some word -> word
    | None -> ( match y_verb_suffix rv word with Some word -> word | None -> verb_suffix rv word)
  in
  without_accents (residual_suffix rv word)
