(* https://snowballstem.org/algorithms/finnish/stemmer.html *)

open Word

let vowels = set "aeiouyäö"
let vowels_without_y = set "aeiouäö"
let before_particle = set "aeiouyäönt"
let endings_of_stems = set "aäei"
let particles = table [ ("kin kaan kään ko kö han hän pa pä", `Particle); ("sti", `Adverb) ]

let particle r1 r2 word =
  match ending ~from:r1 particles word with
  | Some (at, `Particle) when before before_particle word at -> upto word at
  | Some (at, `Adverb) when at >= r2 -> upto word at
  | _ -> word

let possessives = table [ ("si", `Si); ("ni", `Ni); ("nsa nsä mme nne", `Cut); ("an", `An); ("än", `Aen); ("en", `En) ]
let before_an = table [ ("ta ssa sta lla lta na", ()) ]
let before_aen = table [ ("tä ssä stä llä ltä nä", ()) ]
let before_en = table [ ("lle ine", ()) ]

let possessive r1 word =
  match ending ~from:r1 possessives word with
  | None -> word
  | Some (at, action) -> (
      let short = upto word at in
      let after endings = if ending endings short <> None then short else word in
      match action with
      | `Si -> if ends word "k" at then word else short
      | `Ni -> if ends short "kse" at then upto short (at - 1) ^ "i" else short
      | `Cut -> short
      | `An -> after before_an
      | `Aen -> after before_aen
      | `En -> after before_en)

let long = table [ ("aa ee ii oo uu ää öö", ()) ]
let is_long word at = ending long (upto word at) <> None

let cases =
  table
    [ ("han", `After "a"); ("hen", `After "e"); ("hin", `After "i"); ("hon", `After "o"); ("hän", `After "ä"); ("hön", `After "ö"); ("siin den tten", `Vi);
      ("seen", `Long); ("n", `N); ("a ä", `Consonant_vowel); ("tta ttä", `After "e");
      ("ta tä ssa ssä sta stä lla llä lta ltä lle na nä ksi ine", `Cut) ]

(* Whether an ending of a case was cut, and the word without it. *)
let case r1 word =
  match ending ~from:r1 cases word with
  | None -> (false, word)
  | Some (at, action) -> (
      let cut condition = if condition then (true, upto word at) else (false, word) in
      let n () =
        let at = String.length word - 1 in
        (true, upto word (if is_long word at || ends word "ie" at then previous word at else at))
      in
      match action with
      | `After text -> cut (ends word text at)
      | `Vi -> if ends word "i" at && before vowels_without_y word (at - 1) then cut true else n ()
      | `Long -> if is_long word at then cut true else n ()
      | `N -> n ()
      | `Consonant_vowel -> cut (before vowels word at && other_before vowels word (previous word at))
      | `Cut -> cut true)

let comparisons = table [ ("mpi mpa mpä mmi mma mmä", `Not_po); ("impi impa impä immi imma immä eja ejä", `Cut) ]

let cut_comparison r2 table word =
  match ending ~from:r2 table word with
  | Some (at, `Not_po) when ends word "po" at -> word
  | Some (at, _) -> upto word at
  | None -> word

let plural = table [ ("i j", ()) ]
let i_plural r1 word = match ending ~from:r1 plural word with Some (at, ()) -> upto word at | None -> word
let after_t = table [ ("mma", `Not_po); ("imma", `Cut) ]

let t_plural r1 r2 word =
  let at = String.length word - 1 in
  if ends word "t" (at + 1) && at > r1 && before vowels word at then cut_comparison r2 after_t (upto word at) else word

let tidy r1 word =
  let last word = String.length word - 1 in
  let word = if is_long word (String.length word) && previous word (previous word (String.length word)) >= r1 then without_last word else word in
  let word =
    let at = if word = "" then 0 else previous word (String.length word) in
    if at > r1 && before endings_of_stems word (String.length word) && other_before vowels word at then upto word at else word
  in
  let word = if last word > r1 && (ends word "oj" (last word + 1) || ends word "uj" (last word + 1)) then without_last word else word in
  let word = if last word > r1 && ends word "jo" (last word + 1) then without_last word else word in
  (* A double consonant at the end, before whatever vowels, becomes a single one. *)
  let rec consonant at = if before vowels word at then consonant (previous word at) else at in
  let at = consonant (String.length word) in
  if at = 0 then word
  else
    let start = previous word at in
    if ends word (String.sub word start (at - start)) start then upto word start ^ from word at else word

let stem word =
  let r1, r2 = regions vowels word in
  let cut, word = particle r1 r2 word |> possessive r1 |> case r1 in
  let word = cut_comparison r2 comparisons word in
  tidy r1 (if cut then i_plural r1 word else t_plural r1 r2 word)
