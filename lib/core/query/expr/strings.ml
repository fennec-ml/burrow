open Refused
open Term

let timestamp seconds count =
  let p = Calendar.(parts utc (Int64.mul (Int64.of_int seconds) 1000L)) in
  Printf.sprintf "%s %2d %02d:%02d:%02d:%d" (String.sub "JanFebMarAprMayJunJulAugSepOctNovDec" ((3 * p.month) - 3) 3) p.day p.hour p.minute p.second count

(* what the oldest of these operators take for a string *)
let text op = function
  | Bson.String s -> s
  | v when nothing v -> ""
  | Symbol s | Code s -> s
  | Int n -> string_of_int n
  | Int64 n -> Int64.to_string n
  | Float f -> Printf.sprintf "%g" f
  | Decimal128 s -> s
  | Date ms -> Date_text.iso ms
  | Timestamp { t; i } -> timestamp t i
  | v -> needs 16007 op "a string" v

let concat op env terms =
  let size = ref 0 in
  let read t =
    match value env t with
    | Bson.String s -> size := !size + String.length s; s
    | v -> if nothing v then raise_notrace Exit else needs 16702 op "strings" v
  in
  match List.map read terms with
  | [ s ] -> str s
  | l -> check_text !size; str (String.concat "" l)
  | exception Exit -> Null

let changed f = unary (fun op v -> str (f (text op v)))
let any_case = binary (fun op a b -> let a = String.uppercase_ascii (text op a) in sign (String.compare a (String.uppercase_ascii (text op b))))
let length code f = unary (fun op v -> match v with String s -> int (f s) | v -> needs code op "a string" v)

(* ---- parts ------------------------------------------------------------------------ *)

let part_by take c =
  let s, from, length = three c in
  combine c [ s; from; length ] (fun env ->
      let s = text c.op (value env s) in
      let from = value env from in
      str (take c.op s from (value env length)))

let by_bytes op s from length =
  let start = "a place to begin at" in
  if not (Num.is_number from) then needs 16034 op start from;
  if not (Num.is_number length) then needs 16035 op "a length" length;
  let first = as_long from in
  if first < 0L then needs 50752 op start from;
  let length = as_long length in
  let size = String.length s in
  let first = if first > Int64.of_int size then size else Int64.to_int first in
  let last = if length < 0L || length > Int64.of_int (size - first) then size else first + Int64.to_int length in
  let inside i = i < size && not (Text.is_lead s.[i]) in
  if inside first then refuse 28656 "%s begins inside of a character" op;
  if inside last then refuse 28657 "%s ends inside of a character" op;
  String.sub s first (last - first)

(* [n] characters after a place; what is no UTF-8 is refused as far as it is looked at *)
let rec skip op code s at n =
  if n = 0 || at >= String.length s then min at (String.length s)
  else
    match Text.size s.[at] with
    | 0 -> Text.broken code op
    | size when size > 4 -> Text.broken (code + 1) op
    | size -> skip op code s (at + size) (n - 1)

let by_points op s first size =
  let start = "a place to begin at" in
  let from = small 34450 op start first in
  let length = small 34452 op "a length" size in
  if length < 0 then needs 34454 op "a length" size;
  if from < 0 then needs 34455 op start first;
  let first = skip op 34456 s 0 from in
  String.sub s first (skip op 34458 s first length - first)

(* ---- searching ---------------------------------------------------------------------- *)

let index_of ~points code c =
  let terms = between 2 4 c in
  let string code = function Bson.String s -> s | v -> needs code c.op "strings" v in
  let search env s sub rest =
    let from, until = bounds c ~wrong:40096 ~negative:40097 env rest in
    let size = String.length s in
    if not points then Text.index s sub ~from ~until:(min until size)
    else if s = "" && sub = "" && from = 0 then 0
    else
      let rec check at = if at < size then match Text.size s.[at] with 0 -> Text.broken 40095 c.op | n -> check (at + n) in
      let rec skip at n = if n = 0 || at >= size then at else skip (at + Text.size s.[at]) (n - 1) in
      if not (Text.is_ascii s) then check 0;
      let first = skip 0 from in
      if first >= size || (sub <> "" && not (Text.is_lead sub.[0])) then -1
      else
        match Text.index s sub ~from:first ~until:size with
        | -1 -> -1
        (* only the first character has to be before the end *)
        | found -> let i = from + Text.points ~from:first s found in if i < until then i else -1
  in
  combine c terms (fun env ->
      match terms with
      | s :: sub :: rest -> (
        match value env s with
        | v when nothing v -> Null
        | s ->
          let s = string code s in
          let sub = string (code + 1) (value env sub) in
          int (search env s sub rest))
      | _ -> Null)

(* the places of something in a string: for each its first and last byte, and those of its groups *)
let places op : Bson.t -> string -> (int * int) array list = function
  | String "" -> Regexes.all_matches ~at_end:true (Pattern.compile "")
  | String sub ->
    fun s ->
      let[@tail_mod_cons] rec go from =
        match Text.index s sub ~from ~until:(String.length s) with
        | -1 -> []
        | first -> let last = first + String.length sub in [| (first, last) |] :: go last
      in
      go 0
  | regex -> (
    match Regexes.compile op regex missing with
    | Some p -> fun s -> Regexes.check_input op s; Regexes.all_matches ~at_end:true p s
    | None -> fun _ -> [])

(* what is between the places, and after each its groups *)
let pieces s places =
  let text (first, last) = str (if first < 0 then "" else String.sub s first (last - first)) in
  let[@tail_mod_cons] rec go at = function
    | [] -> [ text (at, String.length s) ]
    | groups :: rest -> text (at, fst groups.(0)) :: captured groups 1 rest
  and[@tail_mod_cons] captured groups i rest =
    if i = Array.length groups then go (snd groups.(0)) rest else text groups.(i) :: captured groups (i + 1) rest
  in
  Bson.Array (go 0 places)

let split c =
  let s, by = two c in
  let places =
    prepared [ by ] (fun env ->
        match value env by with
        | String "" -> refuse 40087 "%s needs something to split by" c.op
        | (String _ | Regex _) as by -> places c.op by
        | v -> needs 40086 c.op "a string or a regular expression to split by" v)
  in
  combine c [ s; by ] (fun env ->
      let v = value env s in
      if nothing (value env by) || nothing v then Null
      else match v with String s -> pieces s (places env s) | v -> needs 40085 c.op "a string to split" v)

(* the same for a text, of which there can be millions, without a list of them *)
let replaced_text s sub ~all by =
  let b = Buffer.create (String.length s) and length = String.length s in
  let rec go n at =
    Pace.at n;
    match if n = 0 || all then Text.index s sub ~from:at ~until:length else -1 with
    | -1 -> Buffer.add_substring b s at (length - at)
    | first ->
      Buffer.add_substring b s at (first - at);
      check_text (Buffer.length b + String.length by);
      Buffer.add_string b by;
      go (n + 1) (first + String.length sub)
  in
  go 0 0;
  Buffer.contents b

let replaced s places by =
  let b = Buffer.create (String.length s) in
  let until at next = Buffer.add_substring b s at (next - at) in
  let one at groups =
    let first, last = groups.(0) in
    until at first;
    check_text (Buffer.length b + String.length by);
    Buffer.add_string b by;
    last
  in
  let last = List.fold_left one 0 places in
  until last (String.length s);
  Buffer.contents b

let replace ~all c =
  let parts = named c ~not_object:51751 ~unknown:51750 [ "input"; "find"; "replacement" ] in
  let input = need c 51749 "input" parts in
  let what = need c 51748 "find" parts in
  let by = need c 51747 "replacement" parts in
  let places = prepared [ what ] (fun env -> places c.op (value env what)) in
  let check code v = match v with Bson.String _ -> () | v -> if not (nothing v) then needs code c.op "strings" v in
  Computed
    (fun env ->
      let input = value env input in
      let what = value env what in
      let by = value env by in
      check 10503904 input;
      (match what with Regex _ -> () | v -> check 10503903 v);
      check 10503902 by;
      match (input, what, by) with
      | _ when nothing what -> Null
      | String s, String sub, String by when sub <> "" -> str (replaced_text s sub ~all by)
      | String s, _, String by -> str (replaced s (match places env s with first :: _ when not all -> [ first ] | l -> l) by)
      | _ -> Null)

(* ---- trimming --------------------------------------------------------------------------- *)

let blanks = " \t\n\r\011\012\000\u{a0}\u{1680}\u{2000}\u{2001}\u{2002}\u{2003}\u{2004}\u{2005}\u{2006}\u{2007}\u{2008}\u{2009}\u{200a}"

let most_characters = 4096

(* those of ASCII, and the longer ones *)
let characters op s =
  let rec go found at =
    if at = String.length s then found
    else
      match Text.size s.[at] with
      | 0 -> Text.broken 5156305 op
      | n when at + n > String.length s -> Text.broken 5156304 op
      | n -> go (String.sub s at n :: found) (at + n)
  in
  if String.length s > most_characters then
    refuse 12066800 "%s requires 'chars' to be not greater than %d bytes, got %d bytes instead." op most_characters (String.length s);
  let short, long = List.partition (fun c -> String.length c = 1) (go [] 0) in
  (String.concat "" short, long)

let trimmed ~left ~right (short, long) s =
  let rec first at =
    if at = String.length s then at
    else if s.[at] < '\x80' then if Text.has short s.[at] then first (at + 1) else at
    else match List.find_opt (fun c -> Text.is_at s c at) long with Some c -> first (at + String.length c) | None -> at
  in
  let first = if left then first 0 else 0 in
  let ends at c = let start = at - String.length c in start >= first && Text.is_at s c start in
  let rec last at =
    if at = first then at
    else if s.[at - 1] < '\x80' then if Text.has short s.[at - 1] then last (at - 1) else at
    else match List.find_opt (ends at) long with Some c -> last (at - String.length c) | None -> at
  in
  String.sub s first ((if right then last (String.length s) else String.length s) - first)

let trim ~left ~right c =
  let parts = named c ~not_object:50696 ~unknown:50694 [ "input"; "chars" ] in
  let input = need c 50695 "input" parts and given = part_or (str blanks) "chars" parts in
  let chars =
    prepared [ given ] (fun env ->
        match value env given with
        | String s -> Some (characters c.op s)
        | v -> if nothing v then None else needs 50700 c.op "a string as 'chars'" v)
  in
  combine c [ input; given ] (fun env ->
      match value env input with
      | String s -> ( match chars env with Some chars -> str (trimmed ~left ~right chars s) | None -> Null)
      | v when nothing v -> Null
      | v -> needs 50699 c.op "a string" v)

let find : string -> (call -> t) option = function
  | "$concat" -> Some (nary In_order concat)
  | "$toLower" -> Some (changed String.lowercase_ascii)
  | "$toUpper" -> Some (changed String.uppercase_ascii)
  | "$strcasecmp" -> Some any_case
  | "$strLenBytes" -> Some (length 34473 String.length)
  | "$strLenCP" -> Some (length 34471 (fun s -> Text.points s (String.length s)))
  | "$substr" | "$substrBytes" -> Some (part_by by_bytes)
  | "$substrCP" -> Some (part_by by_points)
  | "$indexOfBytes" -> Some (index_of ~points:false 40091)
  | "$indexOfCP" -> Some (index_of ~points:true 40093)
  | "$split" -> Some split
  | "$replaceOne" -> Some (replace ~all:false)
  | "$replaceAll" -> Some (replace ~all:true)
  | "$trim" -> Some (trim ~left:true ~right:true)
  | "$ltrim" -> Some (trim ~left:true ~right:false)
  | "$rtrim" -> Some (trim ~left:false ~right:true)
  | _ -> None
