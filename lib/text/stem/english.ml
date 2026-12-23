(* https://snowballstem.org/algorithms/english/stemmer.html, "Porter 2", as MongoDB has it *)

open Word

let vowels = set "aeiouy"
let vowels_wxy = set "aeiouywxY"
let before_li = set "cdeghkmnrt"

let irregular = function
  | "skis" -> Some "ski"
  | "skies" -> Some "sky"
  | "dying" -> Some "die"
  | "lying" -> Some "lie"
  | "tying" -> Some "tie"
  | "idly" -> Some "idl"
  | "gently" -> Some "gentl"
  | "ugly" -> Some "ugli"
  | "early" -> Some "earli"
  | "only" -> Some "onli"
  | "singly" -> Some "singl"
  | ("sky" | "news" | "howe" | "atlas" | "cosmos" | "bias" | "andes") as word -> Some word
  | _ -> None

let is_done_after_plural = function "inning" | "outing" | "canning" | "herring" | "earring" | "proceed" | "exceed" | "succeed" -> true | _ -> false

let regions word =
  match List.find_opt (fun start -> String.starts_with ~prefix:start word) [ "gener"; "commun"; "arsen" ] with
  | Some start -> (String.length start, region vowels word (String.length start))
  | None -> regions vowels word

(* The word before this place ends in a short syllable. *)
let short word at =
  other_before vowels word at
  &&
  let vowel = previous word at in
  before vowels word vowel
  &&
  let start = previous word vowel in
  start = 0 || (other_before vowels_wxy word at && other_before vowels word start)

let has_vowel word at = past vowels (upto word at) 0 <> None
let possessive = table [ ("' 's 's'", ()) ]
let plural = table [ ("sses", `Ss); ("ied ies", `I); ("s", `S); ("us ss", `Keep) ]

let step_1a word =
  let word = match ending possessive word with Some (at, ()) -> upto word at | None -> word in
  match ending plural word with
  | Some (at, `Ss) -> upto word at ^ "ss"
  | Some (at, `I) -> upto word at ^ if at > 0 && previous word at > 0 then "i" else "ie"
  | Some (at, `S) when at > 0 && has_vowel word (previous word at) -> upto word at
  | _ -> word

let past_forms = table [ ("eed eedly", `Eed); ("ed edly ing ingly", `Cut) ]
let after_cut = table [ ("at bl iz", `E); ("bb dd ff gg mm nn pp rr tt", `Double) ]

let step_1b r1 word =
  match ending past_forms word with
  | Some (at, `Eed) when at >= r1 -> upto word at ^ "ee"
  | Some (at, `Cut) when has_vowel word at -> (
      let word = upto word at in
      match ending after_cut word with
      | Some (_, `E) -> word ^ "e"
      | Some (_, `Double) -> without_last word
      | None -> if at = r1 && short word at then word ^ "e" else word)
  | _ -> word

let step_1c word =
  let at = String.length word - 1 in
  if (ends word "y" (at + 1) || ends word "Y" (at + 1)) && other_before vowels word at && previous word at > 0 then upto word at ^ "i" else word

let nouns =
  table
    [ ("tional", `By "tion"); ("enci", `By "ence"); ("anci", `By "ance"); ("abli", `By "able"); ("entli", `By "ent"); ("izer ization", `By "ize");
      ("ational ation ator", `By "ate"); ("alism aliti alli", `By "al"); ("fulness fulli", `By "ful"); ("ousli ousness", `By "ous");
      ("iveness iviti", `By "ive"); ("biliti bli", `By "ble"); ("ogi", `Og); ("lessli", `By "less"); ("li", `Li) ]

let step_2 r1 word =
  match ending nouns word with
  | Some (at, action) when at >= r1 -> (
      match action with
      | `By text -> upto word at ^ text
      | `Og when ends word "l" at -> upto word at ^ "og"
      | `Li when before before_li word at -> upto word at
      | `Og | `Li -> word)
  | _ -> word

let adjectives = table [ ("tional", `By "tion"); ("ational", `By "ate"); ("alize", `By "al"); ("icate iciti ical", `By "ic"); ("ful ness", `By ""); ("ative", `Ative) ]

let step_3 r1 r2 word =
  match ending adjectives word with
  | Some (at, `By text) when at >= r1 -> upto word at ^ text
  | Some (at, `Ative) when at >= r2 && at >= r1 -> upto word at
  | _ -> word

let rest = table [ ("al ance ence er ic able ible ant ement ment ent ism ate iti ous ive ize", `Cut); ("ion", `Ion) ]

let step_4 r2 word =
  match ending rest word with
  | Some (at, action) when at >= r2 && (action = `Cut || ends word "s" at || ends word "t" at) -> upto word at
  | _ -> word

let step_5 r1 r2 word =
  let at = String.length word - 1 in
  if ends word "e" (at + 1) && (at >= r2 || (at >= r1 && not (short word at))) then upto word at
  else if ends word "ll" (at + 1) && at >= r2 then upto word at
  else word

let mark = consonants ~first:"y" ~after:"y" vowels
let unmark = vowels_again "Y"

let stem word =
  match irregular word with
  | Some stem -> stem
  | None when letters word < 3 -> word
  | None ->
      let word = if word.[0] = '\'' then from word 1 else word in
      let marked = mark word in
      let r1, r2 = regions marked in
      let stem = step_1a marked in
      let stem =
        if is_done_after_plural stem then stem else step_1b r1 stem |> step_1c |> step_2 r1 |> step_3 r1 r2 |> step_4 r2 |> step_5 r1 r2
      in
      if marked == word then stem else unmark stem
