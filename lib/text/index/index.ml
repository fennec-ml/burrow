type document = Query.Text_index.document = { id : string; prefix : string; value : Bson.t }

(* Those with the same prefix come one after the other: their numbers are close together then, and all their words before those of the next. *)
let by_prefix documents =
  let add document groups =
    match groups with
    | (prefix, those) :: others when String.equal prefix document.prefix -> (prefix, document :: those) :: others
    | _ -> (document.prefix, [ document ]) :: groups
  in
  List.fold_right add (List.stable_sort (fun a b -> String.compare a.prefix b.prefix) documents) []

(* What is known of the documents so far, the last one first. *)
type known = { next : int; documents : (string * Score.string_ array) list; languages : Language.t list }

(* Writes the words of the documents with one prefix. *)
let write fields vocabulary writer ~base known (prefix, documents) =
  let words = ref [] and odd = ref Postings.Nothing in
  let analyse known { id; value; _ } =
    let number = known.next in
    let gather (word : Vocabulary.word) places =
      (match word.postings with Nothing -> words := word :: !words | Document _ -> ());
      Vocabulary.set_postings word (Document { number; places; before = word.postings })
    in
    let { Analysis.strings; odd = is_odd; languages } = Analysis.document vocabulary fields value gather in
    if strings = [||] then known
    else begin
      if is_odd then odd := Document { number; places = []; before = !odd };
      let others = List.filter (fun language -> not (List.memq language known.languages)) languages in
      { next = number + 1; documents = (id, strings) :: known.documents; languages = others @ known.languages }
    end
  in
  let known = List.fold_left analyse known documents in
  let list = Postings.writer () in
  let add key postings =
    Postings.restart list ~base;
    Postings.add_all list postings;
    if Postings.documents list > 0 then Segment.add writer (prefix ^ key) list
  in
  let word (word : Vocabulary.word) =
    add word.key word.postings;
    Vocabulary.set_postings word Nothing
  in
  List.iter word (List.sort Vocabulary.order !words);
  add Term.odd !odd;
  known

(* The joining of parts keeps up with the documents that come, for each is joined a few times only. *)
let work written = 65_536 + (8 * written)

let add fields table shelf documents =
  let written = ref 0 in
  let write writer ~first =
    let nothing = { next = first; documents = []; languages = [] } in
    let known = Vocabulary.use (fun vocabulary -> List.fold_left (write fields vocabulary writer ~base:first) nothing (by_prefix documents)) in
    written := Segment.written writer;
    (List.rev known.documents, known.languages)
  in
  let shelf = Shelf.add table shelf write in
  if !written > 0 then Shelf.settle table shelf ~work:(work !written) else shelf

(* What is known of the words of one part is in memory until it is written. *)
let together = 4 * 1024 * 1024

let length fields { value; _ } =
  let sum = ref 0 in
  Fields.iter fields value (fun text ~weight:_ _ -> sum := !sum + String.length text);
  !sum

let in_parts fields documents =
  let put document (parts, size) =
    let length = length fields document in
    match parts with part :: others when size + length <= together -> ((document :: part) :: others, size + length) | _ -> ([ document ] :: parts, length)
  in
  fst (List.fold_right put documents ([], 0))

let write fields table ~gone ~come =
  let parts = in_parts fields come in
  let shelf = List.fold_left (Shelf.remove table) (Shelf.read table) gone in
  Shelf.save table (List.fold_left (add fields table) shelf parts)

let number = Documents.number
let at_a_time = 16 * 1024 * 1024

let tidy table =
  match Shelf.one_part table (Shelf.read table) ~work:at_a_time with
  | None -> true
  | Some shelf ->
      Shelf.save table shelf;
      false
