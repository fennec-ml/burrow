(* Mails in German and in English, on Burrow and on a mongod: what an index of their words takes, and how fast it finds something.

   mails.exe 200000                      with a mongod of its own, if one is installed
   mails.exe 200000 mongodb://localhost  with one that is there, whose database "mails" is dropped *)

let mails = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 50_000
let d = Bson.doc
let i = Bson.int
let s = Bson.str

(* the [k]th number of the mail [n], from 0 to 1, as if by chance *)
let some n k =
  let mixed n shift factor = (n lxor (n lsr shift)) * factor in
  let n = mixed (mixed ((n * 4096) + k + 0x1e3779b97f4a7c15) 30 0x3f58476d1ce4e5b9) 27 0x14d049bb133111eb in
  float_of_int (n land 0xffffffffffff) /. float_of_int 0x1000000000000

let among n k many = int_of_float (some n k *. float many)

(* ---- the words of a language: each is made from its number, and the more often it is used the shorter it is ------------------ *)

type language = { small : string array; syllables : string array; endings : string array }

let split = String.split_on_char ' '

let german =
  { small = Array.of_list (split "der die und in den von zu das mit sich des auf für ist im dem nicht ein eine als auch es an werden aus er hat dass sie nach");
    syllables =
      Array.of_list
        (split
           "ab ber bung dach fahr feld fern für gang gen gut grö hal haus heit hof kar kel kund land lauf licht mel müh nach rech rei rung schaf \
            schein schön schul sen stel stra süd tag tel trag tür ver vor wag wal wei wer wör wun zei zim");
    endings = [| ""; "e"; "en"; "er"; "es"; "ung"; "ungen"; "lich"; "keit" |] }

let english =
  { small = Array.of_list (split "the of and to in a is that it was for on are as with his they at be this have from or had by not but what all were");
    syllables =
      Array.of_list
        (split
           "bal ber bit con cor den dis ex fer for gar gen har ket land lar lin man mer mi net num off out pa per pla por pre pro ran ri rock sal \
            sen ser sion sta ster sub tan ter ton tra tri ver wa wer");
    endings = [| ""; "s"; "ed"; "ing"; "er"; "ly"; "ness" |] }

let rec stem ({ syllables; _ } as language) number =
  let count = Array.length syllables in
  if number < count then syllables.(number) else stem language ((number / count) - 1) ^ syllables.(number mod count)

let words = 30_000

(* how often a word is used is one through its number, as in every language *)
let number n k below = int_of_float (3. *. ((float (below + 3) /. 3.) ** some n k)) - 3

(* half of them have none *)
let ending n k { endings; _ } = endings.(int_of_float ((some n k ** 3.) *. float (Array.length endings)))

let language n = if n mod 3 = 2 then english else german

let word n k =
  let language = language n in
  match among n k 100 with
  | c when c < 45 -> language.small.(number n (k + 1) (Array.length language.small))
  | c when c < 98 -> stem language (number n (k + 1) words) ^ ending n (k + 2) language
  | _ -> string_of_int (among n (k + 1) 100_000)

let text n k ~words =
  let b = Buffer.create (7 * words) in
  for j = 0 to words - 1 do
    Buffer.add_string b (word n (k + (4 * j)));
    Buffer.add_string b (match among n (k + (4 * j) + 3) 15 with 0 -> ", " | 1 -> ". " | _ -> " ")
  done;
  Buffer.contents b

let boxes = 20
let minutes n = Bson.Date (Int64.of_int (1_700_000_000_000 + (n * 60_000)))

(* its body has about two thousand letters *)
let mail n =
  d
    ([ ("_id", i n); ("box", i (among n 1 boxes)); ("at", minutes n); ("seen", Bson.bool (some n 2 < 0.9)); ("subject", s (text n 100 ~words:(3 + among n 3 6)));
       ("body", s (text n 200 ~words:(150 + among n 4 300))) ]
     @ if language n == english then [ ("language", s "english") ] else [])

let indexes = [ ("mails", "words", [ ("subject", s "text"); ("body", s "text") ], false) ]
let options = [ ("weights", d [ ("subject", i 10) ]); ("default_language", s "german") ]

(* ---- what is asked ------------------------------------------------------------------------------------------------------------ *)

let by_score = d [ ("score", d [ ("$meta", s "textScore") ]) ]
let search text = ("$text", d [ ("$search", s (String.concat " " text)) ])
let phrase text = "\"" ^ String.concat " " text ^ "\""

(* one of the words that half of the German mails have, one that some hundred have, and one that is in a few *)
let frequent n = stem german (n mod 10)
let common n = stem german (1000 + (n mod 1000))
let rare n = stem german (20_000 + (n * 7919 mod 10_000)) ^ "keit"

let queries : (string * int * (Burrow_db.t -> int -> unit)) list =
  let c db = Burrow_db.collection db "mails" in
  let find ?sort ?limit q db = ignore (Burrow_db.find (c db) (Backend.query ~selector:(d q) ?sort ?limit ~fields:(d [ ("subject", i 1) ]) ())) in
  let best q db = find q ~sort:by_score ~limit:20 db and count q db = ignore (Burrow_db.count (c db) (d q)) in
  let day n = let from = n * 7919 mod mails in ("at", d [ ("$gte", minutes from); ("$lt", minutes (from + 1440)) ]) in
  [ ("all with a rare word", 500, fun db n -> find [ search [ rare n ] ] db);
    ("how many have a frequent word", 5, fun db n -> count [ search [ frequent n ] ] db);
    ("the best 20 with a common word", 50, fun db n -> best [ search [ common n ] ] db);
    ("the best 20 with a frequent word", 5, fun db n -> best [ search [ frequent n ] ] db);
    ("the best 20 with one of three words", 5, fun db n -> best [ search [ frequent n; common n; rare n ] ] db);
    ("the best 20 with one but not another", 5, fun db n -> best [ search [ frequent n; "-" ^ frequent (n + 1) ] ] db);
    ("20 with two words", 50, fun db n -> find [ search [ phrase [ common n ]; phrase [ frequent n ] ] ] ~limit:20 db);
    ("20 with a phrase of two", 5, fun db n -> find [ search [ phrase [ frequent n; frequent (n + 1) ] ] ] ~limit:20 db);
    ("the best 20 in a box", 5, fun db n -> best [ ("box", i (n mod boxes)); search [ frequent n ] ] db);
    ("all of one day with a frequent word", 5, fun db n -> find [ day n; search [ frequent n ] ] db) ]

let writes : (string * int * (Burrow_db.t -> int -> unit)) list =
  let c db = Burrow_db.collection db "mails" in
  let set n field v db = ignore (Burrow_db.update (c db) ~multi:false ~upsert:false (d [ ("_id", i (n * 31 mod mails)) ]) (d [ ("$set", d [ (field, v) ]) ])) in
  [ ("insert a mail", 1000, fun db n -> ignore (Burrow_db.insert (c db) (mail (mails + n))));
    ("mark one as seen", 1000, fun db n -> set n "seen" (Bson.bool (n mod 2 = 0)) db);
    ("change the subject of one", 500, fun db n -> set n "subject" (s (text (mails + n) 100 ~words:5)) db);
    ("remove one", 1000, fun db n -> ignore (Burrow_db.remove (c db) (d [ ("_id", i (mails + n)) ]))) ]

let measure (side : Sides.side) =
  let loaded = Sides.load side ("mails", mail, mails) in
  let built = List.map (Sides.index ~options side) indexes in
  let size = side.size () in
  let asked = List.map (Sides.ask side ~runs:3) queries in
  ((loaded :: built) @ asked @ List.map (Sides.ask side ~runs:1) writes, size)

let () =
  Burrow_text.install ();
  let address = if Array.length Sys.argv > 2 then Some Sys.argv.(2) else None in
  Sides.table ~name:"mails" ~title:(Printf.sprintf "%d mails" mails) ?address measure
