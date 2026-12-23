(* https://snowballstem.org/algorithms/french/stemmer.html *)

open Word

let vowels = set "aeiouyâàëéêèïîôûù"
let keeps_s = set "aiouès"

(* A u or i between vowels, a y beside one and a u after q are consonants. *)
let mark =
  let also word at =
    if word.[at] = 'y' && here vowels word (at + 1) then Some at
    else if word.[at] = 'q' && at + 1 < String.length word && word.[at + 1] = 'u' then Some (at + 1)
    else None
  in
  consonants ~between:"ui" ~after:"y" ~also vowels

let unmark = vowels_again "IUY"

(* RV: behind the third letter if the word begins with two vowels or with one of three exceptions, else behind the first vowel after the first letter. *)
let verb_region word =
  let length = String.length word in
  if length = 0 then 0
  else
    let second = next word 0 in
    let third = if second < length then next word second else length in
    if here vowels word 0 && here vowels word second && third < length then next word third
    else if List.exists (fun prefix -> String.starts_with ~prefix word) [ "par"; "col"; "tap" ] then 3
    else Option.value (past vowels word second) ~default:length

let suffixes =
  table
    [ ("ance iqUe isme able iste eux ances iqUes ismes ables istes", `Cut); ("atrice ateur ation atrices ateurs ations", `Ation); ("logie logies", `By "log");
      ("usion ution usions utions", `By "u"); ("ence ences", `By "ent"); ("ement ements", `Ement); ("ité ités", `Ite); ("if ive ifs ives", `If);
      ("eaux", `Eau); ("aux", `Al); ("euse euses", `Euse); ("issement issements", `Issement); ("amment", `Amment); ("emment", `Emment); ("ment ments", `Ment) ]

let before_ement = table [ ("iv", `Iv); ("eus", `Eus); ("abl iqU", `Cut); ("ièr Ièr", `Ier) ]
let before_ite = table [ ("abil", `By "abl"); ("ic", `By "iqU"); ("iv", `Cut) ]

(* The word without this ending if it lies in R2, else with another one instead. *)
let cut_or r2 word at by = if at >= r2 then upto word at else upto word at ^ by
let ic r2 word = if ends word "ic" (String.length word) then cut_or r2 word (String.length word - 2) "iqU" else word

let at_ic r2 word =
  let at = String.length word - 2 in
  if ends word "at" (at + 2) && at >= r2 then ic r2 (upto word at) else word

let ement rv r1 r2 word =
  match ending before_ement word with
  | Some (at, `Iv) when at >= r2 ->
      let word = upto word at in
      if ends word "at" at && at - 2 >= r2 then upto word (at - 2) else word
  | Some (at, `Eus) -> if at >= r2 then upto word at else if at >= r1 then upto word at ^ "eux" else word
  | Some (at, `Cut) when at >= r2 -> upto word at
  | Some (at, `Ier) when at >= rv -> upto word at ^ "i"
  | _ -> word

let ite r2 word =
  match ending before_ite word with
  | Some (at, `By text) -> cut_or r2 word at text
  | Some (at, `Cut) when at >= r2 -> upto word at
  | _ -> word

(* [`Done] if there was a suffix, [`Verb] if what is left may end as a verb. *)
let standard_suffix rv r1 r2 word =
  match ending suffixes word with
  | None -> `Verb word
  | Some (at, action) -> (
      let short = upto word at in
      let inside region result = if at >= region then `Done result else `Verb word in
      match action with
      | `Cut -> inside r2 short
      | `Ation -> inside r2 (ic r2 short)
      | `By text -> inside r2 (short ^ text)
      | `Ement -> inside rv (ement rv r1 r2 short)
      | `Ite -> inside r2 (ite r2 short)
      | `If -> inside r2 (at_ic r2 short)
      | `Eau -> `Done (short ^ "eau")
      | `Al -> inside r1 (short ^ "al")
      | `Euse -> inside r1 (cut_or r2 word at "eux")
      | `Issement -> if other_before vowels word at then inside r1 short else `Verb word
      | `Amment -> `Verb (if at >= rv then short ^ "ant" else word)
      | `Emment -> `Verb (if at >= rv then short ^ "ent" else word)
      | `Ment -> `Verb (if before vowels word at && previous word at >= rv then short else word))

let i_verbs =
  table
    [ ("îmes ît îtes i ie ies ir ira irai iraIent irais irait iras irent irez iriez irions irons iront is issaIent issais issait issant issante issantes \
        issants isse issent isses issez issiez issions issons it", ()) ]

let verbs =
  table
    [ ("ions", `Ions); ("é ée ées és èrent er era erai eraIent erais erait eras erez eriez erions erons eront ez iez", `Cut);
      ("âmes ât âtes a ai aIent ais ait ant ante antes ants as asse assent asses assiez assions", `E) ]

let verb_suffix rv r2 word =
  match ending ~from:rv i_verbs word with
  | Some (at, ()) when at > rv && other_before vowels word at -> Some (upto word at)
  | _ -> (
      match ending ~from:rv verbs word with
      | Some (at, `Ions) when at >= r2 -> Some (upto word at)
      | Some (at, `Cut) -> Some (upto word at)
      | Some (at, `E) -> Some (upto word (if at > rv && ends word "e" at then at - 1 else at))
      | _ -> None)

let residues = table [ ("ion", `Ion); ("ier ière Ier Ière", `I); ("e", `Cut); ("ë", `E) ]

let residual_suffix rv r2 word =
  let last = String.length word - 1 in
  let word = if ends word "s" (last + 1) && other_before keeps_s word last then upto word last else word in
  match ending ~from:rv residues word with
  | Some (at, `Ion) when at >= r2 && (ends word "s" at || ends word "t" at) -> upto word at
  | Some (at, `I) -> upto word at ^ "i"
  | Some (at, `Cut) -> upto word at
  | Some (at, `E) when at - 2 >= rv && ends word "gu" at -> upto word at
  | _ -> word

let tidy word =
  let last = String.length word - 1 in
  if ends word "Y" (last + 1) then upto word last ^ "i" else if ends word "ç" (last + 1) then upto word (last - 1) ^ "c" else word

let doubles = table [ ("enn onn ett ell eill", ()) ]
let un_double word = if ending doubles word <> None then without_last word else word

(* An accented e before the last consonants loses its accent. *)
let un_accent word =
  let rec consonants at = if other_before vowels word at then consonants (previous word at) else at in
  let at = consonants (String.length word) in
  if at < String.length word && (ends word "é" at || ends word "è" at) then upto word (at - 2) ^ "e" ^ from word at else word

let stem word =
  let word = mark word in
  let rv = verb_region word and r1, r2 = regions vowels word in
  let word =
    match standard_suffix rv r1 r2 word with
    | `Done word -> tidy word
    | `Verb word -> ( match verb_suffix rv r2 word with Some word -> tidy word | None -> residual_suffix rv r2 word)
  in
  un_double word |> un_accent |> unmark
