(* https://snowballstem.org/algorithms/italian/stemmer.html *)

open Word

let vowels = set "aeiouàèìòù"
let last_vowels = set "aeioàèìò"

let pronouns =
  table
    [ ("ci gli la le li lo mi ne si ti vi sene gliela gliele glieli glielo gliene mela mele meli melo mene tela tele teli telo tene cela cele celi celo cene vela \
        vele veli velo vene", ()) ]

let before_pronoun = table [ ("ando endo", ""); ("ar er ir", "e") ]

let attached_pronoun rv word =
  match ending pronouns word with
  | None -> word
  | Some (pronoun, ()) -> ( match ending before_pronoun (upto word pronoun) with Some (at, by) when at >= rv -> upto word pronoun ^ by | _ -> word)

let suffixes =
  table
    [ ("anza anze ico ici ica ice iche ichi ismo ismi abile abili ibile ibili ista iste isti istà istè istì oso osi osa ose mente atrice atrici ante anti", `Cut);
      ("azione azioni atore atori", `Ic); ("logia logie", `By "log"); ("uzione uzioni usione usioni", `By "u"); ("enza enze", `By "ente");
      ("amento amenti imento imenti", `Verb); ("amente", `Amente); ("ità", `Ita); ("ivo ivi iva ive", `At_ic) ]

let before_amente = table [ ("iv", `Iv); ("os ic abil", `Cut) ]
let before_ita = table [ ("abil ic iv", ()) ]
let ic = table [ ("ic", ()) ]
let at = table [ ("at", ()) ]

(* The word without one more ending if that lies in R2, and whether there was one. *)
let cut r2 endings word = match ending endings word with Some (at, _) when at >= r2 -> (true, upto word at) | _ -> (false, word)

let amente r2 word =
  match ending before_amente word with
  | Some (place, `Iv) when place >= r2 -> snd (cut r2 at (upto word place))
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
      | `Ic -> inside r2 (snd (cut r2 ic short))
      | `By text -> inside r2 (short ^ text)
      | `Verb -> inside rv short
      | `Amente -> inside r1 (amente r2 short)
      | `Ita -> inside r2 (snd (cut r2 before_ita short))
      | `At_ic -> inside r2 (match cut r2 at short with true, word -> snd (cut r2 ic word) | false, word -> word))

let verbs =
  table
    [ ("ammo ando ano are arono asse assero assi assimo ata ate ati ato ava avamo avano avate avi avo emmo enda ende endi endo erà erai eranno ere erebbe \
        erebbero erei eremmo eremo ereste eresti erete erò erono essero ete eva evamo evano evate evi evo Yamo iamo immo irà irai iranno ire irebbe irebbero irei \
        iremmo iremo ireste iresti irete irò irono isca iscano isce isci isco iscono issero ita ite iti ito iva ivamo ivano ivate ivi ivo ono uta ute uti uto ar \
        ir", ()) ]

let verb_suffix rv word = match ending ~from:rv verbs word with Some (at, ()) -> upto word at | None -> word

let vowel_suffix rv word =
  let last = if word = "" then 0 else previous word (String.length word) in
  let word =
    if before last_vowels word (String.length word) && last >= rv then if ends word "i" last && last - 1 >= rv then upto word (last - 1) else upto word last
    else word
  in
  let last = String.length word - 1 in
  if (ends word "ch" (last + 1) || ends word "gh" (last + 1)) && last - 1 >= rv then upto word last else word

let with_grave_accents = replace [ ("á", "à"); ("é", "è"); ("í", "ì"); ("ó", "ò"); ("ú", "ù"); ("qu", "qU") ]
let mark = consonants ~between:"ui" vowels
let unmark = vowels_again "IU"

let stem word =
  let word = mark (with_grave_accents word) in
  let rv = romance_region vowels word and r1, r2 = regions vowels word in
  let word = attached_pronoun rv word in
  let word = match standard_suffix rv r1 r2 word with Some word -> word | None -> verb_suffix rv word in
  unmark (vowel_suffix rv word)
