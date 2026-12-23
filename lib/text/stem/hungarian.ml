(* https://snowballstem.org/algorithms/hungarian/stemmer.html, as it was before 2013: with õ and û where the language has ő and ű *)

open Word

let vowels = set "aeiouáéíóöõúüû"
let digraphs = [ "dzs"; "cs"; "gy"; "ly"; "ny"; "sz"; "ty"; "zs" ]

(* R1: behind the first consonant after a vowel at the beginning, where a consonant may have several letters; else behind the first vowel. *)
let region word =
  let length = String.length word in
  if length > 0 && here vowels word 0 then
    let rec consonant at = if at < length && here vowels word at then consonant (next word at) else at in
    let at = consonant 0 in
    let starts digraph = at + String.length digraph <= length && ends word digraph (at + String.length digraph) in
    if at >= length then length else match List.find_opt starts digraphs with Some digraph -> at + String.length digraph | None -> next word at
  else Option.value (past vowels word 0) ~default:length

let doubles = table [ ("bb cc ccs dd ff gg ggy jj kk ll lly mm nn nny pp rr ss ssz tt tty vv zz zzs", ()) ]
let is_double word = ending doubles word <> None

(* Of ccs remains cs: the letter before the last one goes. *)
let undouble word =
  let last = previous word (String.length word) in
  upto word (previous word last) ^ from word last

(* An ending that was joined to the word by doubling its last consonant. *)
let joined endings r1 word =
  match ending endings word with Some (at, ()) when at >= r1 && is_double (upto word at) -> undouble (upto word at) | _ -> word

let change endings r1 word = match ending endings word with Some (at, by) when at >= r1 -> upto word at ^ by | _ -> word
let instrumental = joined (table [ ("al el", ()) ])
let factive = joined (table [ ("á é", ()) ])
let last_vowel = change (table [ ("á", "a"); ("é", "e") ])

let cases =
  table
    [ ("ban ben ba be ra re nak nek val vel tól tõl ról rõl ból bõl hoz hez höz nál nél ig at et ot öt ért képp képpen kor ul ül vá vé onként enként \
        anként ként en on an ön n t", "") ]

let case r1 word = match ending cases word with Some (at, _) when at >= r1 -> last_vowel r1 (upto word at) | _ -> word
let special_case = change (table [ ("én", "e"); ("án ánként", "a") ])
let other_case = change (table [ ("astul estül stul stül", ""); ("ástul", "a"); ("éstül", "e") ])
let owned = change (table [ ("oké öké aké eké ké éi é", ""); ("éké ééi éé", "e"); ("áké áéi", "a") ])

let one_owner =
  change
    (table
       [ ("ünk unk nk juk jük uk ük em om am m od ed ad öd d ja je a e o", ""); ("ánk ájuk ám ád á", "a"); ("énk éjük ém éd é", "e") ])

let many_owners =
  change
    (table
       [ ("jaim jeim aim eim im jaid jeid aid eid id jai jei ai ei i jaink jeink eink aink ink jaitok jeitek aitok eitek itek jeik jaik aik eik ik", "");
         ("áim áid ái áink áitok áik", "a"); ("éim éid éi éink éitek éik", "e") ])

let plural = change (table [ ("ák", "a"); ("ék", "e"); ("ök ok ek ak k", "") ])

let stem word =
  let r1 = region word in
  List.fold_left (fun word step -> step r1 word) word
    [ instrumental; case; special_case; other_case; factive; owned; one_owner; many_owners; plural ]
