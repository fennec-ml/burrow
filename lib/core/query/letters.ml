type set = (int * int) list

let last = 0x10ffff

let normal ranges : set =
  let rec merge : set -> set = function
    | (a, b) :: (c, d) :: rest when c <= b + 1 -> merge ((a, max b d) :: rest)
    | r :: rest -> r :: merge rest
    | [] -> []
  in
  merge (List.sort (fun (a, _) (b, _) -> Int.compare a b) ranges)

let complement (set : set) : set =
  let rec go from = function
    | (a, b) :: rest -> if a > from then (from, a - 1) :: go (b + 1) rest else go (b + 1) rest
    | [] -> if from <= last then [ (from, last) ] else []
  in
  go 0 set

let rec has (set : set) c = match set with [] -> false | (a, b) :: rest -> c >= a && (c <= b || has rest c)

let digit = [ (48, 57) ]
let word = [ (48, 57); (65, 90); (95, 95); (97, 122) ]
let space = [ (9, 13); (32, 32) ]
let vertical = [ (10, 13); (0x85, 0x85); (0x2028, 0x2029) ]

let horizontal =
  [ (9, 9); (32, 32); (0xa0, 0xa0); (0x1680, 0x1680); (0x180e, 0x180e); (0x2000, 0x200a); (0x202f, 0x202f); (0x205f, 0x205f); (0x3000, 0x3000) ]

let ascii = function
  | "alpha" -> Some [ (65, 90); (97, 122) ]
  | "lower" -> Some [ (97, 122) ]
  | "upper" -> Some [ (65, 90) ]
  | "alnum" -> Some [ (48, 57); (65, 90); (97, 122) ]
  | "ascii" -> Some [ (0, 127) ]
  | "blank" -> Some [ (9, 9); (32, 32) ]
  | "cntrl" -> Some [ (0, 31); (127, 127) ]
  | "digit" -> Some digit
  | "graph" -> Some [ (33, 126) ]
  | "print" -> Some [ (32, 126) ]
  | "punct" -> Some [ (33, 47); (58, 64); (91, 96); (123, 126) ]
  | "space" -> Some space
  | "word" -> Some word
  | "xdigit" -> Some [ (48, 57); (65, 70); (97, 102) ]
  | _ -> None

let properties = ref (fun (_ : string) -> Refused.unlinked 51091 "Unicode tables" "Burrow_system.install ()")

(* names may have any case, and blanks, _ and - anywhere *)
let bare name = String.of_seq (Seq.filter (fun c -> not (String.contains "_- \t" c)) (String.to_seq (String.lowercase_ascii name)))

let rec property name =
  match bare name with
  | "any" -> Some [ (0, last) ]
  | "lc" | "l&" -> union [ "Lu"; "Ll"; "Lt" ] []
  | "xan" -> union [ "L"; "N" ] []
  | "xwd" -> union [ "L"; "N" ] [ (95, 95) ]
  | "xsp" | "xps" -> union [] (horizontal @ vertical)
  | _ -> Option.map normal (!properties name)

and union names more =
  let sets = List.filter_map property names in
  if List.compare_lengths sets names = 0 then Some (normal (List.concat (more :: sets))) else None

let unicode = function
  | "alpha" -> property "L"
  | "lower" -> property "Ll"
  | "upper" -> property "Lu"
  | "alnum" -> property "Xan"
  | "word" -> property "Xwd"
  | "digit" -> property "Nd"
  | "space" -> property "Xsp"
  | "blank" -> Some horizontal
  | "cntrl" -> property "Cc"
  (* all but blanks, controls and what is no character; a few that only say in which direction to write count as such *)
  | "graph" -> Option.map complement (union [ "Z"; "Cc"; "Cn"; "Co"; "Cs" ] [ (0x61c, 0x61c); (0x180e, 0x180e); (0x2066, 0x2069) ])
  | "print" -> Option.map complement (union [ "Zl"; "Zp"; "Cc"; "Cn"; "Co"; "Cs" ] [ (0x61c, 0x61c); (0x2066, 0x2069) ])
  | "punct" -> union [ "P" ] [ (36, 36); (43, 43); (60, 62); (94, 94); (96, 96); (124, 124); (126, 126) ]
  | name -> ascii name

(* what a set leads to in the table of [Capitals]: with [step] 1 to the small letters of its own, with -1 back from its small letters *)
let lead step set =
  let table = Lazy.force Capitals.table and found = ref set in
  let rec go a b i =
    if i < Array.length table && (step < 0 || table.(i) <= b) then begin
      let d = table.(i + 2) in
      let from = if step = 1 then 0 else d in
      let first = table.(i) + from and last = table.(i + 1) + from in
      if a <= last && b >= first then
        if d <> 1 then found := (Int.max a first + (step * d), Int.min b last + (step * d)) :: !found
        else for c = Int.max a first to Int.min b last do if (c - first) land 1 = 0 then found := (c + step, c + step) :: !found done;
      go a b (i + 3)
    end
  in
  List.iter (fun (a, b) -> go a b 0) set;
  normal !found

let any_case = function
  (* most often it is one letter of ASCII, of which two have a third form: the sign for Kelvin, and a long s *)
  | [ (c, d) ] as set when c = d && c < 128 ->
    let small = c lor 32 in
    let others = if small = 107 then [ (0x212a, 0x212a) ] else if small = 115 then [ (0x17f, 0x17f) ] else [] in
    if has [ (97, 122) ] small then (small - 32, small - 32) :: (small, small) :: others else set
  | set -> lead (-1) (lead 1 set)

let small c =
  let table = Lazy.force Capitals.table in
  let rec go i =
    if i >= Array.length table || c < table.(i) then c
    else if c <= table.(i + 1) && (table.(i + 2) <> 1 || (c - table.(i)) land 1 = 0) then c + table.(i + 2)
    else go (i + 3)
  in
  go 0
