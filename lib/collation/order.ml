module Ints = Hashtbl.Make (Int)

(* What is known of a character is an entry, one number: where its elements begin, how many they are, and two marks. A composed
   character has no elements; in their place, as primary weights, are the characters that it consists of. *)
type entry = int

let unknown = -1
let begins_longer e = e land 1 = 1
let composed e = e land 2 = 2
let count e = (e lsr 2) land 63
let at e = e lsr 8

type t = {
  pages : Bytes.t array;  (* of 256 entries, each four bytes *)
  base : Bytes.t array;  (* what they were when this began, for those are not its own *)
  elements : Elements.t;
  steps : int Ints.t;  (* the longer texts as a tree: from a node and a character to a node. That of one character is the character *)
  ends : entry Ints.t;  (* what a text that ends in a node has *)
  classes : int Ints.t;
  zeros : int array;
  moves : (int * int) list;
}

(* ---- asking ------------------------------------------------------------------- *)

let elements t = t.elements
let moves t = t.moves
let found table key = match Ints.find table key with x -> x | exception Not_found -> unknown
let edge node c = (node lsl 21) lor c
let step t node c = found t.steps (edge node c)
let ending t node = found t.ends node
let find t c = Int32.to_int (Bytes.get_int32_ne t.pages.(c lsr 8) (4 * (c land 255)))
let class_of t c = if c < 0x300 then 0 else Int.max 0 (found t.classes c)

let digit t c =
  let rec last low high =
    if high - low = 1 then t.zeros.(low)
    else
      let middle = (low + high) / 2 in
      if t.zeros.(middle) <= c then last middle high else last low middle
  in
  if c < 0x660 then if c >= 48 && c < 58 then c - 48 else unknown else match c - last 0 (Array.length t.zeros) with d when d < 10 -> d | _ -> unknown

let implicit c =
  if Ideographs.among c then Ideographs.primary (Ideographs.rank c)
  else
    let n = c + 1 in
    0xfe000000 lor ((4 + (n / 4572 mod 251)) lsl 16) lor ((2 + (n / 18 mod 254)) lsl 8) lor (2 + (n mod 18 * 14))

let moved t primary =
  let rec by added = function (from, n) :: rest when from <= primary -> by n rest | _ -> added in
  primary + (by 0 t.moves lsl 24)

let compressible primary =
  let first = primary lsr 24 in
  (first >= 0x5f && first <= 0x7c) || first = 0xfe

let those_of t e =
  let own = Elements.create (count e) in
  Elements.append own t.elements ~at:(at e) ~count:(count e);
  own

let elements_of t c = match find t c with e when e = unknown -> [ (implicit c, Elements.common) ] | e -> Elements.to_list (those_of t e)

(* ---- making one ----------------------------------------------------------------- *)

let create ~classes ~zeros =
  let pages = Array.make 0x1100 (Bytes.make 1024 '\255') in
  { pages = Array.copy pages; base = pages; elements = Elements.create 32768; steps = Ints.create 2048; ends = Ints.create 2048;
    classes = Ints.of_seq (List.to_seq classes); zeros = Array.of_list zeros; moves = [] }

let with_moves t moves = { t with moves }

let derive t ~moves =
  { t with pages = Array.copy t.pages; base = t.pages; elements = Elements.copy t.elements; steps = Ints.copy t.steps; ends = Ints.copy t.ends; moves }

let set t c entry =
  let page = c lsr 8 in
  if t.pages.(page) == t.base.(page) then t.pages.(page) <- Bytes.copy t.base.(page);
  Bytes.set_int32_ne t.pages.(page) (4 * (c land 255)) (Int32.of_int entry)

let entry t elements =
  let at = Elements.length t.elements in
  List.iter (fun (primary, weights) -> Elements.add t.elements primary weights) elements;
  (at lsl 8) lor (List.length elements lsl 2)

let compose t c parts = set t c (entry t (List.map (fun part -> (part, 0)) parts) lor 2)

let define t text elements =
  match text with
  | [] -> ()
  | [ c ] ->
    let before = find t c in
    set t c (entry t elements lor if before <> unknown && begins_longer before then 1 else 0)
  | first :: rest ->
    let own = match find t first with -1 -> entry t [ (implicit first, Elements.common) ] | e -> e in
    if not (begins_longer own) then set t first (own lor 1);
    let onwards node c =
      match step t node c with
      | -1 ->
        let next = 0x110000 + Ints.length t.steps in
        Ints.add t.steps (edge node c) next;
        next
      | next -> next
    in
    Ints.replace t.ends (List.fold_left onwards first rest) (entry t elements)

(* ---- looking through one ---------------------------------------------------------- *)

let characters t = List.filter (fun c -> find t c <> unknown) (List.init 0x110000 Fun.id)
let steps t = List.sort (fun (_, _, a) (_, _, b) -> Int.compare a b) (Ints.fold (fun edge next all -> (edge lsr 21, edge land 0x1fffff, next) :: all) t.steps [])

let longer t =
  let before = Ints.create 1024 in
  Ints.iter (fun edge node -> Ints.replace before node (edge lsr 21, edge land 0x1fffff)) t.steps;
  let rec text node rest = match Ints.find_opt before node with Some (node, c) -> text node (c :: rest) | None -> node :: rest in
  Ints.fold (fun node _ all -> text node [] :: all) t.ends []
