(* Writes the common order as the numbers that Root reads, see Packed. *)

let digits = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let rec number b n =
  let more = n lsr 5 in
  Buffer.add_char b digits.[(n land 31) + if more > 0 then 32 else 0];
  if more > 0 then number b more

let signed b n = number b (if n >= 0 then 2 * n else (-2 * n) - 1)

(* a literal, with what it is *)
let table name what write =
  let b = Buffer.create 4096 in
  write b;
  let text = Buffer.contents b and width = 156 in
  let lines = List.init ((String.length text + width - 1) / width) (fun i -> String.sub text (i * width) (Int.min width (String.length text - (i * width)))) in
  Printf.sprintf "\n(* %s *)\nlet %s =\n  \"%s\"\n" what name (String.concat "\\\n   " lines)

(* those that follow each other, as the first one and the last one *)
let runs l =
  let add runs c = match runs with (first, last) :: rest when c = last + 1 -> (first, c) :: rest | _ -> (c, c) :: runs in
  List.rev (List.fold_left add [] l)

let ranges b l =
  let l = runs l in
  number b (List.length l);
  ignore (List.fold_left (fun last (first, until) -> number b (first - last); number b (until - first); until) 0 l)

(* ---- what elements are made of ------------------------------------------------------- *)

let is_ideograph p = p >= 0xfb000000 && p < 0xfe000000

(* the next weight as far away as this step says, in the third byte or in the second one *)
let after p (by, in_third) =
  let rec up by p = if (p land 255) + by <= 255 then p + by else (up 1 (p lsr 8) lsl 8) + ((p + by + 2) land 255) in
  if in_third then up by p else up by (p lsr 8) lsl 8

let steps = List.concat_map (fun in_third -> List.map (fun by -> (by, in_third)) [ 1; 2; 4; 7; 14 ]) [ true; false ]

let primaries weights b =
  let weights = Array.map (fun p -> p lsr 8) weights in
  let n = Array.length weights in
  let rec length i step = if i + 1 < n && after weights.(i) step = weights.(i + 1) then 1 + length (i + 1) step else 0 in
  let rec go i last =
    if i < n then begin
      let more, (by, in_third) = List.fold_left (fun best step -> let more = length i step in if more > fst best then (more, step) else best) (0, (1, true)) steps in
      let more = if more < 2 then 0 else more in
      number b (weights.(i) - last);
      number b more;
      if more > 0 then number b ((2 * by) + Bool.to_int in_third);
      go (i + more + 1) weights.(i + more)
    end
  in
  go 0 0

let kind (primary, weights) = (weights, primary > 0)

(* the most frequent ones first, and before them all that of a usual letter *)
let kinds elements =
  let count = Hashtbl.create 512 in
  List.iter (fun e -> Hashtbl.replace count (kind e) (1 + Option.value ~default:0 (Hashtbl.find_opt count (kind e)))) elements;
  let usual = (Elements.common, true) in
  usual :: List.filter (( <> ) usual) (List.map fst (List.sort (fun (a, n) (b, m) -> compare (m, a) (n, b)) (List.of_seq (Hashtbl.to_seq count))))

let write_kinds kinds b =
  List.iter (fun (weights, has_primary) -> number b (weights lsr 16); number b ((2 * (weights land 0xffff)) + Bool.to_int has_primary)) kinds

(* ---- the whole ------------------------------------------------------------------------- *)

let common ({ learned; composed; classes; zeros; ideographs } : Common.t) =
  let single, longer = List.partition_map (function [ c ], elements -> Either.Left (c, elements) | said -> Right said) (Learning.said learned) in
  let elements = List.concat_map snd single @ List.concat_map snd longer in
  let weights = Array.of_list (List.filter (fun p -> p > 0 && not (is_ideograph p)) (List.sort_uniq compare (List.map fst elements))) in
  let place = Hashtbl.create 32768 in
  Array.iteri (fun i p -> Hashtbl.replace place p i) weights;
  let rank = Hashtbl.create 100_000 in
  List.iteri (fun i _ -> Hashtbl.replace rank (Ideographs.primary i) i) ideographs;
  let kinds = kinds elements in
  let number_of = Hashtbl.create 512 in
  List.iteri (fun i kind -> Hashtbl.replace number_of kind i) kinds;
  let element b last ((primary, _) as e) =
    number b (Hashtbl.find number_of (kind e));
    if primary = 0 then last
    else if is_ideograph primary then begin number b ((2 * Hashtbl.find rank primary) + 1); last end
    else begin
      let now = Hashtbl.find place primary in
      number b (if now >= last then 4 * (now - last) else (4 * (last - now)) + 2);
      now
    end
  in
  let characters b =
    let usual last = function [ (p, weights) ] -> weights = Elements.common && (not (is_ideograph p)) && p > 0 && Hashtbl.find place p = last + 1 | _ -> false in
    let finish plain = if plain > 0 then number b (2 * plain) in
    let step (next, last, plain) (c, elements) =
      let plain = if c = next then plain else begin finish plain; number b 0; number b (c - next); 0 end in
      if usual last elements then (c + 1, last + 1, plain + 1)
      else begin
        finish plain;
        number b ((2 * List.length elements) + 1);
        (c + 1, List.fold_left (element b) last elements, 0)
      end
    in
    let _, _, plain = List.fold_left step (0, -1, 0) single in
    finish plain
  in
  (* a vowel that is written before its consonant has the elements of both, but those of the consonant first *)
  let own c = Option.value ~default:[] (List.assoc_opt c single) in
  let exchanged, others = List.partition (function [ a; b ], elements -> elements = own b @ own a | _ -> false) longer in
  let behind = List.sort_uniq compare (List.map (fun (text, _) -> List.hd text) exchanged) in
  let consonants vowel = List.filter_map (function [ a; b ], _ when a = vowel -> Some b | _ -> None) exchanged in
  let groups = List.sort_uniq compare (List.map consonants behind) in
  let exchanged b = List.iter (fun group -> ranges b (List.filter (fun vowel -> consonants vowel = group) behind); ranges b group) groups in
  let contractions b =
    List.iter
      (fun (text, elements) ->
        number b (List.length text);
        List.iter (number b) text;
        number b (List.length elements);
        ignore (List.fold_left (element b) 0 elements))
      others
  in
  let decompositions b =
    let step (next, last) (c, parts) =
      number b (c - next);
      number b (List.length parts);
      (c + 1, List.fold_left (fun last part -> signed b (part - last); part) last parts)
    in
    ignore (List.fold_left step (0, 0) composed)
  in
  let classes b =
    let add rows (c, class_) = match rows with (first, last, k) :: rest when c = last + 1 && k = class_ -> (first, c, k) :: rest | _ -> (c, c, class_) :: rows in
    let rows = List.rev (List.fold_left add [] (List.sort compare classes)) in
    ignore (List.fold_left (fun next (first, last, class_) -> number b (first - next); number b (last - first); number b class_; last + 1) 0 rows)
  in
  let zeros b = ignore (List.fold_left (fun last c -> number b (c - last); c) 0 zeros) in
  let ideographs b =
    let next = Array.copy Ideographs.blocks in
    let block c = let rec last i = if i + 1 < Array.length next && Ideographs.blocks.(i + 1) <= c then last (i + 1) else i in last 0 in
    List.iter
      (fun (first, last) ->
        let i = block first in
        let jump = first - next.(i) in
        number b ((2 * (i + (8 * (last - first)))) + Bool.to_int (jump <> 0));
        if jump <> 0 then signed b jump;
        next.(i) <- last + 1)
      (runs ideographs)
  in
  String.concat ""
    [ "(* Written by generate.ml. MongoDB asks ICU, whose order is Unicode's: see LICENSE. The numbers are written as Packed reads them, and Root says\n   what they mean. *)\n";
      table "primaries" "the primary weights of the characters in their order" (primaries weights);
      table "kinds" "the pairs of a secondary and a tertiary weight, the most frequent ones first" (write_kinds kinds);
      table "characters" "the collation elements of the characters, but for the ideographs, and those that are composed of others" characters;
      table "exchanged" "vowels that are written before their consonant and sorted behind it" exchanged;
      table "contractions" "the other texts of several characters that have elements of their own" contractions;
      table "decompositions" "the canonical decompositions" decompositions;
      table "classes" "the combining classes of the marks, as their order" classes;
      table "digits" "the zeros, each followed by the other nine digits" zeros;
      table "ideographs" "the ideographs in their order" ideographs ]
