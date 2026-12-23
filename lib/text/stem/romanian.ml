(* https://snowballstem.org/algorithms/romanian/stemmer.html, as it was before 2024: ş and ţ with a cedilla, not with the comma *)

open Word

let vowels = set "aeiouâîă"

let plurals =
  table
    [ ("ul ului", `By ""); ("aua", `By "a"); ("ea ele elor", `By "e"); ("ii iua iei iile iilor ilor", `By "i"); ("ile", `Ile); ("atei", `By "at"); ("aţie aţia", `By "aţi") ]

let step_0 r1 word =
  match ending plurals word with
  | Some (at, `By text) when at >= r1 -> upto word at ^ text
  | Some (at, `Ile) when at >= r1 && not (ends word "ab" at) -> upto word at ^ "i"
  | _ -> word

let combined =
  table
    [ ("abilitate abilitati abilităi abilităţi", "abil"); ("ibilitate", "ibil"); ("ivitate ivitati ivităi ivităţi", "iv");
      ("icitate icitati icităi icităţi icator icatori iciv iciva icive icivi icivă ical icala icale icali icală", "ic");
      ("ativ ativa ative ativi ativă aţiune atoare ator atori ătoare ător ători", "at"); ("itiv itiva itive itivi itivă iţiune itoare itor itori", "it") ]

let suffixes =
  table
    [ ("at ata ată ati ate ut uta ută uti ute it ita ită iti ite ic ica ice ici ică abil abila abile abili abilă ibil ibila ibile ibili ibilă oasa oasă oase os osi \
        oşi ant anta ante anti antă ator atori itate itati ităi ităţi iv iva ive ivi ivă", `Cut);
      ("iune iuni", `Iune); ("ism isme ist ista iste isti istă işti", `Ist) ]

(* Whether there was a suffix, and the word without it. *)
let standard_suffix r1 r2 word =
  let rec combine found word =
    match ending combined word with Some (at, by) when at >= r1 -> combine true (upto word at ^ by) | _ -> (found, word)
  in
  let found, word = combine false word in
  match ending suffixes word with
  | Some (at, `Cut) when at >= r2 -> (true, upto word at)
  | Some (at, `Iune) when at >= r2 && ends word "ţ" at -> (true, upto word (at - 2) ^ "t")
  | Some (at, `Ist) when at >= r2 -> (true, upto word at ^ "ist")
  | _ -> (found, word)

let verbs =
  table
    [ ("are ere ire âre ind ând indu ându eze ească ez ezi ează esc eşti eşte ăsc ăşti ăşte am ai au eam eai ea eaţi eau iam iai ia iaţi iau ui aşi arăm arăţi ară \
        uşi urăm urăţi ură işi irăm irăţi iră âi âşi ârăm ârăţi âră asem aseşi ase aserăm aserăţi aseră isem iseşi ise iserăm iserăţi iseră âsem âseşi âse âserăm \
        âserăţi âseră usem useşi use userăm userăţi useră", `After_consonant);
      ("ăm aţi em eţi im iţi âm âţi seşi serăm serăţi seră sei se sesem seseşi sese seserăm seserăţi seseră", `Cut) ]

let verb_suffix rv word =
  match ending ~from:rv verbs word with
  | Some (at, `Cut) -> upto word at
  | Some (at, `After_consonant) when at > rv && (other_before vowels word at || ends word "u" at) -> upto word at
  | _ -> word

let last_vowels = table [ ("a e i ie ă", ()) ]
let vowel_suffix rv word = match ending last_vowels word with Some (at, ()) when at >= rv -> upto word at | _ -> word

let mark = consonants ~between:"ui" vowels
let unmark = vowels_again "IU"

let stem word =
  let word = mark word in
  let rv = romance_region vowels word and r1, r2 = regions vowels word in
  let found, word = step_0 r1 word |> standard_suffix r1 r2 in
  (if found then word else verb_suffix rv word) |> vowel_suffix rv |> unmark
