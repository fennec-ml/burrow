(* What one of the forms of a document has to do. *)
type need = Has of string | Begins of string | Ends of string | Is of string
type needs = { is_one_word : bool; each : need list }

let text (Has text | Begins text | Ends text | Is text) = text
let byte_order_mark = "\u{feff}"

let rec has_from form at part = at + String.length part <= Term.length form && (Term.has form ~at part || has_from form (at + 1) part)

let meets form = function
  | Has part -> has_from form 0 part
  | Begins part -> Term.has form ~at:0 part
  | Ends part -> Term.has form ~at:(Term.length form - String.length part) part
  | Is word -> Term.length form = String.length word && Term.has form ~at:0 word

(* Which has so many words of a phrase most likely has the others. *)
let enough = 16

(* An apostrophe is part of a word in one language and not in others, so that "don't" can be one form or two. *)
let needs phrase =
  let words = ref [] in
  Words.iter ~apostrophe:false phrase (fun first last -> words := (first, last) :: !words);
  let length = String.length phrase and quoted = String.contains phrase '\'' in
  let need (first, last) =
    let word = String.sub phrase first (last - first) in
    if quoted || (first = 0 && last = length) then Has word else if last = length then Begins word else if first = 0 then Ends word else Is word
  in
  { is_one_word = !words = [ (0, length) ]; each = List.map need (List.filteri (fun at _ -> at < enough) (List.rev !words)) }

let shows form { is_one_word; each } = is_one_word && List.for_all (meets form) each

(* ---- some of the documents of a part, a bit for each --------------------------------------------------------------- *)

type set = Bytes.t Chunks.t

let bits = 4096
let none () = Chunks.create (fun () -> Bytes.make (bits / 8) '\000')

let add set number =
  let chunk = Chunks.get set (number / bits) and at = number mod bits in
  Bytes.set_uint8 chunk (at / 8) (Bytes.get_uint8 chunk (at / 8) lor (1 lsl (at land 7)))

let mem set number =
  let is_in chunk = let at = number mod bits in Bytes.get_uint8 chunk (at / 8) land (1 lsl (at land 7)) <> 0 in
  match Chunks.find set (number / bits) with Some chunk -> is_in chunk | None -> false

let add_all set reader =
  while Postings.document reader < max_int do
    add set (Postings.document reader);
    Postings.next reader
  done

(* ---- phrases ------------------------------------------------------------------------------------------------------ *)

(* Which documents have a form that does this. One that begins with its stem lies between [low] and [high]. *)
type sought = { need : need; pairs : Pairs.t; low : string; high : string; those : set }

(* The one of a phrase of one word has all of it inside. It may be in a document though none of its words that are in the index has it. *)
type phrase = { is_one_word : bool; is_told : bool; sought : sought list }
type t = { phrases : phrase option list; odd : set; mutable from : string option  (* the word from which on nothing was read yet *) }
type answer = Yes | No | Unsure

let ask t number =
  let is_there { those; _ } = mem those number in
  let answer = function
    | None -> Unsure
    | Some { is_one_word = true; sought; _ } when List.exists is_there sought -> Yes
    | Some { sought; is_told; _ } -> if Option.is_some t.from || mem t.odd number || List.for_all is_there sought || not is_told then Unsure else No
  in
  List.map answer t.phrases

let start table part ~prefix ~languages phrases =
  let postings = Segment.postings table part in
  let odd = none () in
  List.iter (fun entry -> add_all odd (postings entry)) (Segment.starting table part (prefix ^ Term.odd));
  let left_out = List.concat_map (fun (l : Language.t) -> List.map (fun word -> Term.whole (Letters.fold word)) (Array.to_list l.stop_words)) languages in
  (* one that a word can meet which is in no index says nothing, and U+FEFF can be in any of them *)
  let is_told need = not (List.exists (fun word -> meets word need) left_out || has_from (Term.whole (text need)) 0 byte_order_mark) in
  let sought need =
    let is_first, is_last = match need with Has _ -> (false, false) | Begins _ -> (true, false) | Ends _ -> (false, true) | Is _ -> (true, true) in
    let text = text need in
    let low, high = if is_first then (prefix ^ String.sub text 0 1, prefix ^ text ^ "\255") else (prefix, prefix ^ "\255") in
    { need; pairs = Pairs.of_text ~is_first ~is_last text; low; high; those = none () }
  in
  let phrase { is_one_word; each } =
    let told = List.filter is_told each in
    { is_one_word; is_told = told <> []; sought = List.map sought (if is_one_word then each else told) }
  in
  { phrases = List.map (Option.map phrase) phrases; odd; from = Some prefix }

(* That a page has none of them is seen at once. *)
let at_once = 25

let go_on table part ~prefix t =
  let postings = Segment.postings table part and before = String.length prefix in
  let sought = List.concat_map (function Some { sought; _ } -> sought | None -> []) t.phrases in
  let look (place : Segment.place) { need; those; _ } =
    let key = Bytes.unsafe_to_string place.word and upto = place.length in
    (* most end with another letter, which is seen at once, and one that is empty with none *)
    let may_end_with text =
      upto - before > 2 && let last = key.[upto - 1] in (if last > '\002' then last else key.[upto - 3]) = text.[String.length text - 1]
    in
    let may_meet = match need with Has _ | Begins _ -> true | Ends text | Is text -> may_end_with text in
    if may_meet && meets (Term.form ~from:before ~upto key) need then add_all those (postings (Segment.entry place))
  in
  let is_ours (place : Segment.place) =
    let key = Bytes.unsafe_to_string place.word in
    place.length > before && (before = 0 || String.starts_with ~prefix key) && key.[before] <> Term.odd.[0]
  in
  let look_through sought page =
    let place = Segment.before_first page in
    while Segment.next place do if is_ours place then List.iter (look place) sought done
  in
  let may_have page ~from ~last { pairs; low; high; _ } =
    Pairs.may_be_in pairs page && ((String.compare from high <= 0 && String.compare last low >= 0) || Pairs.may_begin_otherwise pairs page)
  in
  let rec read work ~from pages =
    match pages () with
    | Seq.Nil -> None
    | Cons ((last, page), pages) ->
      let sought = List.filter (may_have page ~from ~last) sought in
      if sought <> [] then look_through sought page;
      let work = work - if sought = [] then 1 else at_once in
      if not (String.starts_with ~prefix last) then None else if work <= 0 then Some (last ^ "\000") else read work ~from:last pages
  in
  if sought = [] then t.from <- None else Option.iter (fun from -> t.from <- read at_once ~from (Segment.pages table part ~from)) t.from
