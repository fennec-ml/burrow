type document = Query.Text_index.document = { id : string; prefix : string; value : Bson.t; size : int }

(* the words of the documents with one prefix *)
type words = { prefix : string; lists : (string * Postings.writer) array }

type t = { count : int; documents : (string * Score.strings) list; languages : Language.t list; words : words list }

let documents t = List.rev t.documents
let languages t = t.languages

(* Those with the same prefix come one after the other: their numbers are close together then, and all their words before those of the next. *)
let by_prefix documents =
  let add (document : document) groups =
    match groups with
    | (prefix, those) :: others when String.equal prefix document.prefix -> (prefix, document :: those) :: others
    | _ -> (document.prefix, [ document ]) :: groups
  in
  List.fold_right add (List.stable_sort (fun (a : document) (b : document) -> String.compare a.prefix b.prefix) documents) []

let add fields vocabulary ~pause t (prefix, documents) =
  let words = ref [] and odd = Postings.writer () in
  let analyse t { id; value; size; _ } =
    pause size;
    let gather word places = if Vocabulary.add word t.count places then words := word :: !words in
    let { Analysis.strings; odd = is_odd; languages } = Analysis.document vocabulary fields value gather in
    if strings.each = [||] then t
    else begin
      if is_odd then Postings.add odd t.count Postings.once;
      let others = List.filter (fun language -> not (List.memq language t.languages)) languages in
      { t with count = t.count + 1; documents = (id, strings) :: t.documents; languages = others @ t.languages }
    end
  in
  let t = List.fold_left analyse t documents in
  let sorted = Array.of_list !words and compared = ref 0 in
  let order a b =
    incr compared;
    Query.Pace.at !compared;
    Vocabulary.order a b
  in
  Array.stable_sort order sorted;
  let lists = Array.map (fun (word : Vocabulary.word) -> (word.key, Vocabulary.take word)) sorted in
  let lists = if Postings.documents odd = 0 then lists else Array.append lists [| (Term.odd, odd) |] in
  { t with words = { prefix; lists } :: t.words }

(* So many bytes of text take a millisecond or two. *)
let at_once = 32_768

let make ?(pause = ignore) fields documents =
  let left = ref at_once in
  let pause size =
    Query.Pace.now ();
    left := !left - size;
    if !left <= 0 then begin
      left := at_once;
      pause ()
    end
  in
  let nothing = { count = 0; documents = []; languages = []; words = [] } in
  Vocabulary.use (fun vocabulary -> List.fold_left (add fields vocabulary ~pause) nothing (by_prefix documents))

let write t writer =
  let write { prefix; lists } = Array.iteri (fun at (key, list) -> Query.Pace.at at; Segment.add writer (prefix ^ key) list) lists in
  List.iter write (List.rev t.words)
