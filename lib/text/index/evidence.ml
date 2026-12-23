(* What one of the forms of a document has to do. *)
type need = Has of string | Begins of string | Ends of string | Is of string

let text (Has text | Begins text | Ends text | Is text) = text
let byte_order_mark = "\u{feff}"

let meets form = function
  | Has part -> One.contains form part
  | Begins part -> String.starts_with ~prefix:part form
  | Ends part -> String.ends_with ~suffix:part form
  | Is word -> String.equal form word

(* An apostrophe is part of a word in one language and not in others, so that "don't" can be one form or two. *)
let needs phrase =
  let words = ref [] in
  Words.iter ~apostrophe:false phrase (fun first last -> words := (first, last) :: !words);
  let length = String.length phrase and quoted = String.contains phrase '\'' in
  let need (first, last) =
    let word = String.sub phrase first (last - first) in
    if quoted || (first = 0 && last = length) then Has word else if last = length then Begins word else if first = 0 then Ends word else Is word
  in
  List.map need !words

let shows ~form phrase = match needs phrase with [ (Has word as need) ] -> word = phrase && meets form need | _ -> false

(* ---- some of the documents of a part --------------------------------------------------------------------------- *)

type set = { first : int; bits : Bytes.t }

let set (part : Segment.t) = { first = part.first; bits = Bytes.make (((part.next - part.first) / 8) + 1) '\000' }

let add { first; bits } number =
  let at = number - first in
  Bytes.set_uint8 bits (at / 8) (Bytes.get_uint8 bits (at / 8) lor (1 lsl (at land 7)))

let mem { first; bits } number =
  let at = number - first in
  Bytes.get_uint8 bits (at / 8) land (1 lsl (at land 7)) <> 0

let add_all set reader =
  while Postings.document reader < max_int do
    add set (Postings.document reader);
    Postings.next reader
  done

(* ---- phrases ------------------------------------------------------------------------------------------------------ *)

type t = {
  one_word : set option;  (* those with a form that has all of it inside *)
  met : set list;  (* for each need that only an indexed form can meet, those with one that does *)
  odd : set;
}

type answer = Yes | No | Unsure

let ask t number =
  match t.one_word with
  | Some set when mem set number -> Yes
  | _ -> if List.for_all (fun set -> mem set number) t.met || mem t.odd number then Unsure else No

let read table part ~prefix ~languages phrases =
  let postings = Segment.postings table part in
  let odd = set part in
  List.iter (fun entry -> add_all odd (postings entry)) (Segment.starting table part (prefix ^ Term.odd));
  let left_out = List.concat_map (fun (l : Language.t) -> List.map Letters.fold (Array.to_list l.stop_words)) languages in
  (* U+FEFF can be in any of them *)
  let is_told need = not (List.exists (fun word -> meets word need) left_out || One.contains (text need) byte_order_mark) in
  let phrase = function
    | None -> ([], { one_word = None; met = []; odd })
    | Some phrase ->
        let needs = List.map (fun need -> (need, set part)) (needs phrase) in
        let one_word = match needs with [ (Has word, set) ] when word = phrase -> Some set | _ -> None in
        let met = List.filter_map (fun (need, set) -> if is_told need then Some set else None) needs in
        (needs, { one_word; met; odd })
  in
  let needs, evidence = List.split (List.map phrase phrases) in
  let needs = List.concat needs and before = String.length prefix in
  let word (entry : Segment.entry) =
    let word = String.sub entry.word before (String.length entry.word - before) in
    if word <> Term.odd then
      let form = Term.form word in
      List.iter (fun (need, set) -> if meets form need then add_all set (postings entry)) needs
  in
  if needs <> [] then Seq.iter word (Seq.take_while (fun (e : Segment.entry) -> String.starts_with ~prefix e.word) (Segment.entries table part ~from:prefix));
  evidence
