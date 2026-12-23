(* https://snowballstem.org/algorithms/russian/stemmer.html, as it was before 2019: ё is a letter of its own, and no vowel *)

open Word

let vowels = set "аеиоуыэюя"
let gerunds = table [ ("в вши вшись", `After_a); ("ив ивши ившись ыв ывши ывшись", `Cut) ]

let adjectives = table [ ("ее ие ые ое ими ыми ей ий ый ой ем им ым ом его ого ему ому их ых ую юю ая яя ою ею", ()) ]
let participles = table [ ("ем нн вш ющ щ", `After_a); ("ивш ывш ующ", `Cut) ]
let reflexives = table [ ("ся сь", ()) ]

let verbs =
  table
    [ ("ла на ете йте ли й л ем н ло но ет ют ны ть ешь нно", `After_a);
      ("ила ыла ена ейте уйте ите или ыли ей уй ил ыл им ым ен ило ыло ено ят ует уют ит ыт ены ить ыть ишь ую ю", `Cut) ]

let nouns = table [ ("а ев ов ие ье е иями ями ами еи ии и ией ей ой ий й иям ям ием ем ам ом о у ах иях ях ы ь ию ью ю ия ья я", ()) ]
let derived = table [ ("ост ость", ()) ]
let superlatives = table [ ("ейш ейше", ()) ]

(* The word without the ending, all of which lies in RV, as does the а or я that some of them need before them. *)
let cut rv endings word =
  match ending ~from:rv endings word with
  | Some (at, `Cut) -> Some (upto word at)
  | Some (at, `After_a) when at > rv && (ends word "а" at || ends word "я" at) -> Some (upto word at)
  | _ -> None

let cut_all rv endings word = Option.map (fun (at, ()) -> upto word at) (ending ~from:rv endings word)
let or_same change word = Option.value (change word) ~default:word

let inflection rv word =
  match cut rv gerunds word with
  | Some word -> word
  | None -> (
      let word = or_same (cut_all rv reflexives) word in
      match cut_all rv adjectives word with
      | Some word -> or_same (cut rv participles) word
      | None -> ( match cut rv verbs word with Some word -> word | None -> or_same (cut_all rv nouns) word))

let without rv letter word =
  let length = String.length word in
  if ends word letter length && length - String.length letter >= rv then upto word (length - String.length letter) else word

(* Of a double н at the end only one remains. *)
let single_n rv word = if ends word "нн" (String.length word) && String.length word - 4 >= rv then without rv "н" word else word

let tidy rv word =
  match cut_all rv superlatives word with
  | Some word -> single_n rv word
  | None -> if ends word "ь" (String.length word) then without rv "ь" word else single_n rv word

let stem word =
  let length = String.length word in
  let rv = Option.value (past vowels word 0) ~default:length in
  let r2 = region vowels word (region vowels word 0) in
  let word = inflection rv word |> without rv "и" in
  let word = match ending ~from:rv derived word with Some (at, ()) when at >= r2 -> upto word at | _ -> word in
  tidy rv word
