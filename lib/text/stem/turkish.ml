(* https://snowballstem.org/algorithms/turkish/stemmer.html, by Evren (Kapusuz) Çilden

   The endings follow each other in chains, and one that was cut stays cut when the chain does not go on. So this stemmer reads the word from its
   end with a cursor, as Snowball does: each step moves the cursor and says whether it fits. *)

type word = { mutable text : string; mutable at : int;  (** the cursor *) mutable stop : int;  (** where what is cut next ends *) mutable more : bool }

(* The cursor returns to the same distance from the end, for the end may have been cut. *)
let back word distance = word.at <- String.length word.text - distance
let distance word = String.length word.text - word.at

let rec either steps word =
  match steps with
  | [] -> false
  | step :: others ->
      let start = distance word in
      step word
      ||
      (back word start;
       either others word)

let all steps word = List.for_all (fun step -> step word) steps
let maybe steps word = either [ all steps; Fun.const true ] word

let look step word =
  let start = distance word in
  let fits = step word in
  back word start;
  fits

let is_not step word = not (look step word)

let mark word =
  word.stop <- word.at;
  true

let cut word =
  let ending = word.stop - word.at in
  word.text <- Word.upto word.text word.at ^ Word.from word.text word.stop;
  word.stop <- word.stop - ending;
  true

let letter set word =
  Word.before set word.text word.at
  &&
  (word.at <- Word.previous word.text word.at;
   true)

let any word =
  word.at > 0
  &&
  (word.at <- Word.previous word.text word.at;
   true)

let one_of endings =
  let table = Word.table [ (endings, ()) ] in
  fun word ->
    match Word.ending table (Word.upto word.text word.at) with
    | Some (at, ()) ->
        word.at <- at;
        true
    | None -> false

let vowels = Word.set "aeıioöuü"
let vowel = letter vowels
let u = letter (Word.set "ıiuü")

let other word =
  Word.other_before vowels word.text word.at
  &&
  (word.at <- Word.previous word.text word.at;
   true)

(* Goes back to the next letter of the set. *)
let rec reach set word = Word.before set word.text word.at || (any word && reach set word)

let harmonies =
  List.map (fun (last, before) -> (Word.set last, Word.set before)) [ ("a", "aıou"); ("e", "eiöü"); ("ı", "aı"); ("i", "ei"); ("ou", "ou"); ("öü", "öü") ]

(* The last vowel goes with the one before it. *)
let harmony =
  look (fun word -> reach vowels word && List.exists (fun (last, before) -> letter last word && reach before word) harmonies)

(* A letter that joins the ending to a word whose last letter would not go with it. *)
let joined letter ~after = either [ all [ letter; look after ]; all [ is_not letter; look (all [ any; after ]) ] ]
let n = joined (one_of "n") ~after:vowel
let s = joined (one_of "s") ~after:vowel
let y = joined (one_of "y") ~after:vowel
let optional_u = joined u ~after:other
let possessive = all [ one_of "mız miz muz müz nız niz nuz nüz m n"; optional_u ]
let su = all [ harmony; u; s ]
let lari = one_of "leri ları"
let yu = all [ harmony; u; y ]
let nu = all [ harmony; one_of "nı ni nu nü" ]
let nun = all [ harmony; one_of "ın in un ün"; n ]
let ya = all [ harmony; one_of "a e"; y ]
let na = all [ harmony; one_of "na ne" ]
let da = all [ harmony; one_of "da de ta te" ]
let nda = all [ harmony; one_of "nda nde" ]
let dan = all [ harmony; one_of "dan den tan ten" ]
let ndan = all [ harmony; one_of "ndan nden" ]
let yla = all [ harmony; one_of "la le"; y ]
let ki = one_of "ki"
let nca = all [ harmony; one_of "ca ce"; n ]
let yum = all [ harmony; one_of "ım im um üm"; y ]
let sun = all [ harmony; one_of "sın sin sun sün" ]
let yuz = all [ harmony; one_of "ız iz uz üz"; y ]
let sunuz = one_of "sınız siniz sunuz sünüz"
let lar = all [ harmony; one_of "ler lar" ]
let nuz = all [ harmony; one_of "nız niz nuz nüz" ]
let dur = all [ harmony; one_of "tır tir tur tür dır dir dur dür" ]
let casina = one_of "casına cesine"
let ydu = all [ harmony; one_of "tım tim tum tüm dım dim dum düm tın tin tun tün dın din dun dün tık tik tuk tük dık dik duk dük tı ti tu tü dı di du dü"; y ]
let ysa = all [ one_of "sam san sak sem sen sek sa se"; y ]
let ymus = all [ harmony; one_of "mış miş muş müş"; y ]
let yken = all [ one_of "ken"; y ]
let nothing = Fun.const true

let nominal_verb_endings =
  let person = either [ sunuz; lar; yum; sun; yuz; nothing ] in
  let last word =
    word.more <- false;
    true
  in
  all
    [ mark;
      either
        [ either [ ymus; ydu; ysa; yken ]; all [ casina; person; ymus ]; all [ lar; cut; maybe [ mark; either [ dur; ydu; ysa; ymus ] ]; last ];
          all [ nuz; either [ ydu; ysa ] ]; all [ either [ sunuz; yuz; sun; yum ]; cut; maybe [ mark; ymus ] ]; all [ dur; cut; maybe [ mark; person; ymus ] ] ];
      cut ]

let owner = either [ possessive; su ]

(* The chain of endings before -ki. *)
let rec before_ki word =
  all
    [ mark; ki;
      either
        [ all [ da; cut; maybe [ mark; either [ all [ lar; cut; maybe [ before_ki ] ]; all [ possessive; cut; maybe [ plural_before_ki ] ] ] ] ];
          all [ nun; cut; maybe [ mark; either [ all [ lari; cut ]; all [ mark; owner; cut; maybe [ plural_before_ki ] ]; before_ki ] ] ];
          all [ nda; either [ all [ lari; cut ]; all [ su; cut; maybe [ plural_before_ki ] ]; before_ki ] ] ] ]
    word

and plural_before_ki word = all [ mark; lar; cut; before_ki ] word

let noun_endings =
  let owned = all [ mark; owner; cut; maybe [ plural_before_ki ] ] in
  either
    [ all [ mark; lar; cut; maybe [ before_ki ] ];
      all [ mark; nca; cut; maybe [ either [ all [ mark; lari; cut ]; owned; plural_before_ki ] ] ];
      all [ mark; either [ nda; na ]; either [ all [ lari; cut ]; all [ su; cut; maybe [ plural_before_ki ] ]; before_ki ] ];
      all [ mark; either [ ndan; nu ]; either [ all [ su; cut; maybe [ plural_before_ki ] ]; lari ] ];
      all
        [ mark; dan; cut;
          maybe
            [ mark;
              either [ all [ possessive; cut; maybe [ mark; lar; cut; maybe [ before_ki ] ] ]; all [ lar; cut; maybe [ before_ki ] ]; before_ki ] ] ];
      all [ mark; either [ nun; yla ]; cut; maybe [ either [ plural_before_ki; owned; before_ki ] ] ]; all [ mark; lari; cut ]; before_ki;
      all [ mark; either [ da; yu; ya ]; cut; maybe [ mark; either [ all [ possessive; cut; maybe [ mark; lar ] ]; lar ]; cut; mark; before_ki ] ]; owned ]

(* A stem that ends with d or g has lost a vowel, that of its last syllable. *)
let restore_vowel text =
  let last = { text; at = String.length text; stop = 0; more = true } in
  if look (one_of "d g") last && reach vowels last then
    let vowel = Word.from (Word.upto text last.at) (Word.previous text last.at) in
    text ^ match vowel with "a" | "ı" -> "ı" | "e" | "i" -> "i" | "o" | "u" -> "u" | _ -> "ü"
  else text

let hard = Word.table [ ("b", "p"); ("c", "ç"); ("d", "t"); ("ğ", "k") ]
let harden text = match Word.ending hard text with Some (at, by) -> Word.upto text at ^ by | None -> text

let syllables text =
  let rec count at n = match Word.past vowels text at with Some at -> count at (n + 1) | None -> n in
  count 0 0

let stem text =
  if syllables text < 2 then text
  else begin
    let word = { text; at = String.length text; stop = 0; more = true } in
    ignore (look nominal_verb_endings word);
    if word.more then begin
      ignore (look noun_endings word);
      match word.text with "ad" | "soyad" -> word.text | text -> harden (restore_vowel text)
    end
    else word.text
  end
