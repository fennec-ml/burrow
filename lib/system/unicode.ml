open Unicode_data

(* A set is where it begins and ends, in turn. What is in one of two but not in both has the places that they do not share. *)
let rec either a b =
  match (a, b) with
  | x :: a', y :: b' -> if x < y then x :: either a' b else if y < x then y :: either a b' else either a' b'
  | rest, [] | [], rest -> rest

(* a category like Lu, or all that begin like L *)
let category prefix =
  let name letter = names.(Char.code letter - if letter >= 'a' then 71 else 65) in
  let rec number i n = if i < String.length runs && runs.[i] <= '9' then number (i + 1) ((10 * n) + Char.code runs.[i] - 48) else (i, n) in
  let rec go i from =
    if i = String.length runs then []
    else
      let next, n = number (i + 1) 0 in
      let until = from + max n 1 in
      let rest = go next until in
      if String.starts_with ~prefix (name runs.[i]) then either [ from; until ] rest else rest
  in
  go 0 0

let read words =
  let categories, distances = List.partition (fun word -> word.[0] >= 'A' && word.[0] <= 'Z') (String.split_on_char ' ' words) in
  let rec places from = function [] -> [] | d :: rest -> let at = from + int_of_string ("0x" ^ d) in at :: places at rest in
  List.fold_left (fun set name -> either set (category name)) (places 0 distances) categories

let find ?(extended = true) table name =
  let has entry =
    match String.split_on_char ':' entry with
    | [ names; sets ] when List.mem name (String.split_on_char ' ' names) ->
      let sets = List.map read (String.split_on_char '+' sets) in
      Some (if extended then List.fold_left either [] sets else List.hd sets)
    | _ -> None
  in
  List.find_map has (String.split_on_char ';' table)

let named name =
  match if name = "" || String.length name > 2 then [] else category (String.capitalize_ascii name) with
  | [] -> List.find_map (fun table -> find table name) [ properties; scripts ]
  | set -> Some set

(* Names may have any case, and blanks, _ and - anywhere. *)
let property written =
  let letters = Seq.filter (fun c -> not (String.contains "_- \t" c)) (String.to_seq (String.lowercase_ascii written)) in
  let set =
    match String.split_on_char '=' (String.map (function ':' -> '=' | c -> c) (String.of_seq letters)) with
    | [ name ] -> named name
    | [ ("script" | "sc"); name ] -> find ~extended:false scripts name
    | [ ("scriptextensions" | "scx"); name ] -> find scripts name
    | _ -> None
  in
  let rec ranges = function from :: until :: rest -> (from, until - 1) :: ranges rest | _ -> [] in
  Option.map ranges set
