let mix sum n =
  let sum = (sum lxor n) * 0x2545f4914f6cdd1d in
  sum lxor (sum lsr 32)

let add_word sum word = String.fold_left (fun sum letter -> mix sum (Char.code letter)) sum word

let add_places sum { Postings.longest; others } = List.fold_left (fun sum (string, times) -> mix (mix sum string) times) (mix sum longest) others

(* ---- what the index says of each document ------------------------------------------------------------------------------ *)

type sums = { first : int; each : int array  (* by its number, from [first] on *) }

let of_part table sums part =
  let postings = Segment.postings table part in
  let add (entry : Segment.entry) =
    let word = add_word 0 entry.word and reader = postings entry in
    let rec go seen =
      let number = Postings.document reader in
      if number = max_int then seen
      else begin
        if number < part.first || number >= part.next then Varint.malformed ();
        sums.each.(number - sums.first) <- sums.each.(number - sums.first) + add_places word (Postings.places reader);
        Postings.next reader;
        go (seen + 1)
      end
    in
    if go 0 <> entry.documents then Varint.malformed ()
  in
  Seq.iter add (Segment.entries table part ~from:"")

let sum { first; each } number = if number < first || number - first >= Array.length each then 0 else each.(number - first)

let sums table =
  let shelf = Shelf.read table in
  let parts = Shelf.parts shelf in
  let first = match parts with part :: _ -> part.first | [] -> Shelf.next shelf in
  let sums = { first; each = Array.make (Shelf.next shelf - first) 0 } in
  List.iter (of_part table sums) parts;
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
    match Documents.number table document.id with
    | None -> if own.strings = [||] then Some 0 else None
    | Some number ->
        incr asked;
        if is_right sums document.id number own then Some own.terms else None
  in
  match sums table with
  | sums -> { terms = terms sums; others = (fun () -> Documents.count table - !asked) }
  | exception (Codec.Malformed _ | Query.Refused.Refused _) -> { terms = Fun.const None; others = Fun.const 0 }
