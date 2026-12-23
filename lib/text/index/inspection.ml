let mix sum n =
  let sum = (sum lxor n) * 0x2545f4914f6cdd1d in
  sum lxor (sum lsr 32)

let add_word sum word = String.fold_left (fun sum letter -> mix sum (Char.code letter)) sum word

let add_places sum { Postings.longest; others } = List.fold_left (fun sum (string, times) -> mix (mix sum string) times) (mix sum longest) others

(* ---- what the index says of each document ------------------------------------------------------------------------------ *)

type sums = int array Chunks.t

let at_once = Documents.at_once
let sum sums number = match Chunks.find sums (number / at_once) with Some chunk -> chunk.(number mod at_once) | None -> 0

let of_part table (sums : sums) part =
  let postings = Segment.postings table part in
  let add (entry : Segment.entry) =
    let word = add_word 0 entry.word and reader = postings entry in
    let rec go seen =
      let number = Postings.document reader in
      if number = max_int then seen
      else begin
        let chunk = Chunks.get sums (number / at_once) and at = number mod at_once in
        chunk.(at) <- chunk.(at) + add_places word (Postings.places reader);
        Postings.next reader;
        go (seen + 1)
      end
    in
    if go 0 <> entry.documents then Varint.malformed ()
  in
  Seq.iter add (Segment.entries table part ~from:"")

let sums table =
  let sums = Chunks.create (fun () -> Array.make at_once 0) in
  List.iter (of_part table sums) (Shelf.parts (Shelf.read table));
  sums

(* ---- and what it says itself --------------------------------------------------------------------------------------------- *)

type own = { sum : int; terms : int; strings : Score.string_ array }

let own fields ({ prefix; value; _ } : Query.Text_index.document) =
  let before = add_word 0 prefix in
  let sum = ref 0 and stems = ref [] in
  let add key places = sum := !sum + add_places (add_word before key) places in
  let gather (word : Vocabulary.word) places =
    add word.key places;
    stems := Term.stem word.key :: !stems
  in
  let { Analysis.strings; odd; _ } = Vocabulary.use (fun vocabulary -> Analysis.document vocabulary fields value gather) in
  if odd then add Term.odd Postings.once;
  { sum = !sum; terms = List.length (List.sort_uniq String.compare !stems); strings }

let inspect fields table : Query.Text_index.inspection =
  let around = Documents.near table and asked = ref 0 in
  let is_right sums id number own =
    let around = around number in
    Documents.id around number = Some id && Documents.strings around number = own.strings && sum sums number = own.sum
  in
  let terms sums (document : Query.Text_index.document) =
    let own = own fields document in
    let is_as_it_is number = incr asked; is_right sums document.id number own in
    match Option.map is_as_it_is (Documents.number table document.id) with
    | Some true -> Some own.terms
    | None when own.strings = [||] -> Some 0
    | _ | (exception Codec.Malformed _) -> None
  in
  match sums table with
  | sums -> { terms = terms sums; others = (fun () -> Documents.count table - !asked) }
  | exception (Codec.Malformed _ | Query.Refused.Refused _) -> { terms = Fun.const None; others = Fun.const 0 }
