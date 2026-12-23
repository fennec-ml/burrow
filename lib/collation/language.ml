type ideographs = As_all | Sorted of { first : int; text : string } | By_reading of string

type t = { name : string; usual : Settings.t; like : string option; moves : (int * int) list; letters : string; ideographs : ideographs }

let make ?(usual = Settings.root) ?like ?(moves = []) ?(ideographs = As_all) name letters = { name; usual; like; moves; letters; ideographs }

(* ---- reading ------------------------------------------------------------------- *)

let characters order text = let cs, n = Text.characters order text in Array.to_list (Array.sub cs 0 n)

(* "5c6f02/47/86": hexadecimal digits without the zeros at the end. What is not there is as in most elements. *)
let element text =
  let weight ~digits ~usual s = if s = "" then usual else int_of_string ("0x" ^ s ^ String.make (digits - String.length s) '0') in
  match String.split_on_char '/' text with
  | primary :: rest ->
    let secondary = match rest with s :: _ -> s | [] -> "" and tertiary = match rest with [ _; t ] -> t | _ -> "" in
    let secondary = if secondary = "0" then 0 else weight ~digits:4 ~usual:0x0500 secondary in
    (weight ~digits:8 ~usual:0 primary, (secondary lsl 16) lor weight ~digits:4 ~usual:0x0500 tertiary)
  | [] -> (0, 0)

let define_letters order all =
  let define entry =
    match String.rindex_opt entry '=' with
    | None -> ()
    | Some i ->
      (* the entries are apart by spaces, so that of the space itself has nothing before its elements *)
      let letter = if i = 0 then " " else String.sub entry 0 i in
      let elements = match String.sub entry (i + 1) (String.length entry - i - 1) with "" -> [] | all -> List.map element (String.split_on_char '+' all) in
      Order.define order (characters order letter) elements
  in
  List.iter define (String.split_on_char ' ' all)

(* U+FDD0 and the next character are one text, the first of all that are listed under this letter in a dictionary. The weight of [_] is
   that of a name of several characters, which is among the letters. *)
let rec texts = function
  | 0x5f :: rest -> [] :: texts rest
  | 0xfdd0 :: c :: rest -> [ 0xfdd0; c ] :: texts rest
  | from :: 0x2d :: until :: rest -> List.init (until - from + 1) (fun i -> [ from + i ]) @ texts rest
  | c :: rest -> [ c ] :: texts rest
  | [] -> []

let define_sorted order ~first text =
  let all = texts (characters order text) in
  let weight = Weights.spread ~first ~last:0xfa (List.length all) in
  let has_case c = List.exists (fun (_, weights) -> weights land 0xc000 <> 0) (Order.elements_of order c) in
  (* with a capital letter in it a text is neither in small letters nor in large ones *)
  let weights = function [ _; c ] when has_case c -> Elements.common lor 0x4000 | _ -> Elements.common in
  List.iteri (fun i text -> if text <> [] then Order.define order text [ (weight i lsl 16, weights text) ]) all

(* A Korean syllable is followed by the ideographs that are read like it. They differ from it in the accent of its last letter, and those
   of later syllables that end with the same letter come first. *)
let define_by_reading order text =
  let ending = Hashtbl.create 32 in
  let add letters ideographs =
    if ideographs <> [] then
      let last = List.nth letters (List.length letters - 1) in
      Hashtbl.replace ending last ((List.concat_map (Order.elements_of order) letters, List.rev ideographs) :: Option.value ~default:[] (Hashtbl.find_opt ending last))
  in
  let is_letter c = c >= 0x1100 && c < 0x1200 in
  let rec go letters ideographs = function
    | c :: rest when is_letter c -> if ideographs = [] then go (letters @ [ c ]) [] rest else begin add letters ideographs; go [ c ] [] rest end
    | c :: rest -> go letters (c :: ideographs) rest
    | [] -> add letters ideographs
  in
  go [] [] (characters order text);
  let define syllables =
    let weight = Weights.spread ~first:0x46 ~last:0x7f (List.fold_left (fun n (_, l) -> n + List.length l) 0 syllables) in
    let next = ref 0 in
    let define elements c =
      let last = List.length elements - 1 in
      let accent = (weight !next lsl 16) lor (Elements.common land 0xffff) in
      Order.define order [ c ] (List.mapi (fun i (primary, weights) -> (primary, if i = last then accent else weights)) elements);
      incr next
    in
    List.iter (fun (elements, ideographs) -> List.iter (define elements) ideographs) syllables
  in
  Hashtbl.iter (fun _ syllables -> define syllables) ending

let order ~base t =
  let moves = if t.moves = [] then Order.moves base else t.moves in
  if t.letters = "" && t.ideographs = As_all then Order.with_moves base moves
  else begin
    let order = Order.derive base ~moves in
    define_letters order t.letters;
    (match t.ideographs with
    | As_all -> ()
    | Sorted { first; text } -> define_sorted order ~first text
    | By_reading text -> define_by_reading order text);
    order
  end
