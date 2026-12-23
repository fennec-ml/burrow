type node =
  | Chars of Letters.set
  | Text of string
  | Seq of node list
  | Alt of node list
  | Repeat of { node : node; min : int; max : int; greedy : bool }
  | Group of int * node
  | Atomic of node
  | Ahead of { wanted : bool; node : node }
  | Behind of { wanted : bool; nodes : (int * node) list }
  | Back of { group : group; any_case : bool }
  | At of place
  | Edge of { wanted : bool; word : Letters.set }
  | Keep

and place = Start | Last | End | Line_start | Line_end | From
and group = Nth of int | Named of string

type t = { node : node; groups : int; names : (string * int) list; refers : bool }

let unlimited = max_int
let refuse fmt = Refused.refuse 51091 ("Regular expression is invalid: " ^^ fmt)

(* how many characters it takes, which has to be the same always for what looks behind *)
let rec width = function
  | Chars _ -> 1
  | Text s -> String.fold_left (fun n c -> if Char.code c land 0xc0 = 0x80 then n else n + 1) 0 s
  | Seq l -> List.fold_left (fun n node -> n + width node) 0 l
  | Alt (first :: l) when List.for_all (fun node -> width node = width first) l -> width first
  | Repeat { node; min; max; _ } when min = max -> min * width node
  | Group (_, node) | Atomic node -> width node
  | Alt _ | Repeat _ -> refuse "what looks behind has to have one length"
  | Back _ -> refuse "a reference in what looks behind is not supported"
  | Ahead _ | Behind _ | At _ | Edge _ | Keep -> 0

(* ---- reading ------------------------------------------------------------------ *)

type reader = {
  src : string;
  unicode : bool;  (* whether \w and the like know more than ASCII, which the verb UCP says *)
  mutable pos : int;
  mutable quoted : bool;  (* after \Q *)
  mutable depth : int;  (* of parentheses *)
  mutable groups : int;  (* that began *)
  mutable names : (string * int) list;
  mutable wanted : group list;  (* to which something refers *)
}

(* What letters like in (?i) say. [x] skips white space, and with [xx] also in classes; [plain] makes no groups of parentheses;
   [lazily] swaps [+] and [+?]; [twice] lets groups share a name; [aside] is only looked at. *)
type flags = { i : bool; m : bool; s : bool; x : bool; xx : bool; plain : bool; lazily : bool; twice : bool; aside : bool }

let ended r = r.pos >= String.length r.src

(* a pattern has no null byte, so this is the end *)
let peek r = if ended r then '\000' else r.src.[r.pos]
let rec same s k src i = k = String.length s || (src.[i + k] = s.[k] && same s (k + 1) src i)
let is_at r s = r.pos + String.length s <= String.length r.src && same s 0 r.src r.pos
let skip r n = r.pos <- r.pos + n
let accept r s = is_at r s && (skip r (String.length s); true)
let expect r s = if not (accept r s) then refuse "missing %s" s

let char r =
  let d = String.get_utf_8_uchar r.src r.pos in
  skip r (Uchar.utf_decode_length d);
  Uchar.to_int (Uchar.utf_decode_uchar d)

let span ?(most = max_int) r ok =
  let start = r.pos in
  while (not (ended r)) && r.pos - start < most && ok (peek r) do skip r 1 done;
  String.sub r.src start (r.pos - start)

let is_digit c = c >= '0' && c <= '9'
let is_octal c = c >= '0' && c <= '7'
let is_hex c = is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
let number s = match int_of_string_opt s with Some n when n >= 0 -> n | _ -> refuse "bad number %s" s

(* ---- characters ----------------------------------------------------------------- *)

let one c = [ (c, c) ]

let code s =
  let c = number s in
  if c > Letters.last || (c >= 0xd800 && c <= 0xdfff) then refuse "there is no character %s" s else one c

let braced r base ok =
  let digits = span r ok in
  expect r "}";
  code (base ^ digits)

let property name = match Letters.property name with Some set -> set | None -> refuse "\\p{%s} is not known here" name
let digit r = if r.unicode then property "Nd" else Letters.digit
let word r = if r.unicode then property "Xwd" else Letters.word
let space r = if r.unicode then property "Xsp" else Letters.space

(* what stands for characters after a backslash, in a class and outside *)
let escape ~in_class r =
  if ended r then refuse "\\ at the end";
  let c = char r in
  match if c < 128 then Char.chr c else '\\' with
  | 'd' -> digit r
  | 'D' -> Letters.complement (digit r)
  | 'w' -> word r
  | 'W' -> Letters.complement (word r)
  | 's' -> space r
  | 'S' -> Letters.complement (space r)
  | ('p' | 'P') as p ->
    let braces = accept r "{" in
    let negative = (braces && accept r "^") <> (p = 'P') in
    let name = span r ~most:(if braces then 20 else 1) (fun c -> c <> '}') in
    if braces then expect r "}";
    let letters = String.of_seq (Seq.filter (fun c -> not (String.contains "_- \t" c)) (String.to_seq name)) in
    let set = property (String.capitalize_ascii (String.lowercase_ascii letters)) in
    if negative then Letters.complement set else set
  | 'h' -> Letters.horizontal
  | 'H' -> Letters.(complement horizontal)
  | 'v' -> Letters.vertical
  | 'V' -> Letters.(complement vertical)
  | 'a' -> one 7
  | 'e' -> one 27
  | 'f' -> one 12
  | 'n' -> one 10
  | 'r' -> one 13
  | 't' -> one 9
  | 'b' when in_class -> one 8
  | 'g' when in_class -> one c
  | 'x' -> if accept r "{" then braced r "0x" is_hex else code ("0x0" ^ span ~most:2 r is_hex)
  | 'o' when accept r "{" -> braced r "0o" is_octal
  | 'N' when accept r "{U+" -> braced r "0x" is_hex
  | '0' .. '7' -> skip r (-1); code ("0o0" ^ span ~most:3 r is_octal)
  | 'c' when peek r >= ' ' && peek r <= '~' -> let c = Char.uppercase_ascii (peek r) in skip r 1; one (Char.code c lxor 64)
  | 'a' .. 'z' | 'A' .. 'Z' -> refuse "\\%c is not known or not supported here" (Char.chr c)
  | _ -> one c

(* [:alpha:] at a bracket: where it ends, unless the bracket stands for itself *)
let posix r =
  let n = String.length r.src in
  let kind = if peek r = '[' && r.pos + 2 < n then r.src.[r.pos + 1] else ' ' in
  let rec close i =
    if i + 1 >= n || r.src.[i] = ']' || (r.src.[i] = '[' && r.src.[i + 1] = kind) then None
    else if r.src.[i] = kind && r.src.[i + 1] = ']' then Some i
    else close (if r.src.[i] = '\\' && (r.src.[i + 1] = ']' || r.src.[i + 1] = '\\') then i + 2 else i + 1)
  in
  match kind with ':' | '.' | '=' -> close (r.pos + 2) | _ -> None

type item = One of int | Set of Letters.set | Posix of Letters.set

let item r f =
  if ended r then refuse "missing ]";
  match if r.quoted then None else posix r with
  | None -> ( match if (not r.quoted) && accept r "\\" then escape ~in_class:true r else one (char r) with [ (a, b) ] when a = b -> One a | set -> Set set)
  | Some close ->
    if not (accept r "[:") then refuse "[.a.] and [=a=] are not supported";
    let negative = accept r "^" in
    let name = String.sub r.src r.pos (close - r.pos) in
    r.pos <- close + 2;
    let set = if r.unicode then Letters.unicode name else Letters.ascii (if f.i && (name = "upper" || name = "lower") then "alpha" else name) in
    let set = match set with Some set -> set | None -> refuse "there is no class [:%s:]" name in
    Posix (if negative then Letters.complement set else set)

(* what means nothing in a class *)
let rec skip_in_class r f =
  if accept r "\\E" then (r.quoted <- false; skip_in_class r f)
  else if (not r.quoted) && accept r "\\Q" then (r.quoted <- true; skip_in_class r f)
  else if f.xx && (not r.quoted) && (peek r = ' ' || peek r = '\t') then (skip r 1; skip_in_class r f)

(* after the bracket *)
let class_ r f =
  let is c = skip_in_class r f; peek r = c && not r.quoted in
  let negative = is '^' in
  if negative then skip r 1;
  (* characters as they are written, whose other case counts too, and sets, which stay as they are *)
  let written = ref [] and sets = ref [] and properties = ref false in
  let write a b = if a <= b then written := (a, b) :: !written else refuse "a range is out of order" in
  let add set =
    sets := set;
    if (not r.quoted) && is_at r "-" && not (is_at r "-]") then refuse "a range goes from one character to another"
  in
  (* What is not in a class of ASCII is \D or [:^digit:], with all characters above 255. PCRE2 lets the last class of POSIX decide
     whether these are in, and forgets them if there is a property and the whole is negative. *)
  let narrow = List.map (fun (a, b) -> if a > 0 && a < 256 && b = Letters.last then (a, 255) else (a, b)) in
  let rec go ~first =
    if (not (is ']')) || first then begin
      if (not r.quoted) && (is_at r "\\p" || is_at r "\\P") then properties := true;
      ( match item r f with
        | Set set -> add (set @ !sets)
        | Posix set -> add (set @ narrow !sets)
        | One a when is '-' ->
          skip r 1;
          if is ']' then (write a a; write 45 45) else ( match item r f with One b -> write a b | _ -> refuse "a range goes from one character to another")
        | One a -> write a a);
      go ~first:false
    end
  in
  go ~first:true;
  skip r 1;
  let written = Letters.normal !written in
  let sets = if negative && !properties && not r.unicode then narrow !sets else !sets in
  let set = Letters.normal ((if f.i then Letters.any_case written else written) @ sets) in
  Chars (if negative then Letters.complement set else set)

(* ---- how often --------------------------------------------------------------------- *)

(* what [x] skips *)
let white = Letters.(normal ([ (32, 32); (9, 9); (0x200e, 0x200f) ] @ vertical))

(* what may stand between an item and its quantifier *)
let rec skip_nothing r f =
  if accept r "\\E" then (r.quoted <- false; skip_nothing r f)
  else if r.quoted || ended r then ()
  else if accept r "\\Q" then (r.quoted <- true; skip_nothing r f)
  else if accept r "(?#" then (ignore (span r (fun c -> c <> ')')); expect r ")"; skip_nothing r f)
  else if f.x && peek r = '#' then (ignore (span r (fun c -> c <> '\n')); skip_nothing r f)
  else if f.x then
    let start = r.pos in
    if Letters.has white (char r) then skip_nothing r f else r.pos <- start

(* from how often to how often, if there is a quantifier *)
let times r =
  let start = r.pos in
  if r.quoted then None
  else if accept r "*" then Some (0, unlimited)
  else if accept r "+" then Some (1, unlimited)
  else if accept r "?" then Some (0, 1)
  else if accept r "{" then begin
    let min = span r is_digit in
    let max = if accept r "," then span r is_digit else min in
    if min = "" || not (accept r "}") then (r.pos <- start; None)
    else
      let min = number min and max = if max = "" then unlimited else number max in
      if min > 65535 || (max > 65535 && max < unlimited) then refuse "a quantifier goes up to 65535";
      if max < min then refuse "{%d,%d} is out of order" min max;
      Some (min, max)
  end
  else None

let quantified r f node =
  skip_nothing r f;
  match times r with
  | None -> node
  | Some (min, max) ->
    skip_nothing r f;
    if (not r.quoted) && accept r "+" then Atomic (Repeat { node; min; max; greedy = true })
    else
      let least = (not r.quoted) && accept r "?" in
      Repeat { node; min; max; greedy = least = f.lazily }

(* ---- references ----------------------------------------------------------------------- *)

let name r close =
  let name = span r (fun c -> is_digit c || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c > '\127') in
  if name = "" || is_digit name.[0] || String.length name > 32 then refuse "a name has up to 32 letters, and does not begin with a digit";
  expect r close;
  name

let back r f group =
  r.wanted <- group :: r.wanted;
  Back { group; any_case = f.i }

(* what stands after \g: 1, {-1}, {name} *)
let relative r f =
  let braces = accept r "{" in
  let sign = if accept r "-" then -1 else if accept r "+" then 1 else 0 in
  match span r is_digit with
  | "" when braces && sign = 0 -> back r f (Named (name r "}"))
  | digits ->
    if braces then expect r "}";
    let k = number digits in
    if k = 0 then refuse "there is no group 0";
    back r f (Nth (if sign < 0 then r.groups + 1 - k else if sign > 0 then r.groups + k else k))

(* ---- the whole -------------------------------------------------------------------------- *)

(* what stands after (? *)
let flags r f =
  let none = accept r "^" in
  let rec letters f on =
    let c = peek r in
    skip r 1;
    match c with
    | 'i' -> letters { f with i = on } on
    | 'm' -> letters { f with m = on } on
    | 's' -> letters { f with s = on } on
    | 'x' -> let more = span r (Char.equal 'x') in letters { f with x = on; xx = on && more <> "" } on
    | 'n' -> letters { f with plain = on } on
    | 'U' -> letters { f with lazily = on } on
    | 'J' -> letters { f with twice = on } on
    | '-' when on && not none -> letters f false
    | ')' | ':' -> skip r (-1); f
    | _ -> refuse "unknown or unsupported (?%c" c
  in
  letters (if none then { f with i = false; m = false; s = false; x = false; xx = false; plain = false } else f) true

type atom =
  | Item of node  (* it may be repeated *)
  | Place of node  (* it may not *)
  | Word of node * node  (* a place and an item *)
  | Setting of flags

let newline = one 10
let not_newline = Letters.complement newline
let chars f set = match set with [ (a, b) ] when f.i && a = b -> Chars (Letters.any_case set) | _ -> Chars set

(* one node of several, of which the last comes first *)
let seq nodes =
  let text chars =
    let b = Buffer.create 16 in
    List.iter (fun c -> Buffer.add_utf_8_uchar b (Uchar.of_int c)) chars;
    Text (Buffer.contents b)
  in
  (* [chars] stand before [after] *)
  let rec join chars after = function
    | Chars [ (a, b) ] :: before when a = b -> join (a :: chars) after before
    | nodes -> (
      let after = if chars = [] then after else text chars :: after in
      match nodes with [] -> after | Seq inner :: before -> join [] after (List.rev_append inner before) | node :: before -> join [] (node :: after) before)
  in
  match nodes with [ node ] -> node | _ -> Seq (join [] [] nodes)

let alt nodes =
  let sets = List.filter_map (function Chars set -> Some set | _ -> None) nodes in
  match nodes with [ node ] -> node | _ -> if List.compare_lengths sets nodes = 0 then Chars (Letters.normal (List.concat sets)) else Alt nodes

let rec alternatives r f before =
  let node, f = sequence r f [] in
  (* a setting like (?i) holds for the alternatives after it, too *)
  if accept r "|" then alternatives r f (node :: before) else List.rev (node :: before)

(* and the flags at its end *)
and sequence r f before =
  skip_nothing r f;
  if ended r || ((not r.quoted) && (peek r = '|' || peek r = ')')) then (seq before, f)
  else
    match atom r f with
    | Item node -> sequence r f (quantified r f node :: before)
    | Place node -> sequence r f (node :: before)
    | Word (place, node) -> sequence r f (quantified r f node :: place :: before)
    | Setting f -> sequence r f before

and atom r f =
  if r.quoted then Item (chars f (one (char r)))
  else if Option.is_some (times r) then refuse "nothing to repeat"
  else if accept r "\\" then backslash r f
  else if accept r "(" then parenthesis r f
  else if accept r "[[:<:]]" then Word (Edge { wanted = true; word = word r }, Ahead { wanted = true; node = Chars (word r) })
  else if accept r "[[:>:]]" then Word (Edge { wanted = true; word = word r }, Behind { wanted = true; nodes = [ (1, Chars (word r)) ] })
  else if posix r <> None then refuse "[:alpha:] stands in a class: [[:alpha:]]"
  else if accept r "[" then Item (class_ r f)
  else if accept r "." then Item (Chars (if f.s then [ (0, Letters.last) ] else not_newline))
  else if accept r "^" then Place (At (if f.m then Line_start else Start))
  else if accept r "$" then Place (At (if f.m then Line_end else Last))
  else Item (chars f (one (char r)))

and backslash r f =
  let start = r.pos in
  let c = peek r in
  skip r 1;
  match c with
  | 'b' | 'B' -> Place (Edge { wanted = c = 'b'; word = word r })
  | 'A' -> Place (At Start)
  | 'Z' -> Place (At Last)
  | 'z' -> Place (At End)
  | 'G' -> Place (At From)
  | 'K' -> if f.aside then refuse "\\K stands in what is only looked at" else Place Keep
  | 'R' -> Item (Atomic (Alt [ Seq [ Chars (one 13); Chars newline ]; Chars Letters.vertical ]))
  | 'N' when not (is_at r "{U+") ->
    let after = r.pos in
    if peek r = '{' && times r = None then refuse "\\N{name} is not supported";
    r.pos <- after;
    Item (Chars not_newline)
  | 'g' -> Item (relative r f)
  | 'k' ->
    let close = if accept r "<" then ">" else if accept r "{" then "}" else if accept r "'" then "'" else refuse "\\k needs a name" in
    Item (back r f (Named (name r close)))
  | '1' .. '9' ->
    r.pos <- start;
    let k = number (span r is_digit) in
    if k < 10 || c >= '8' || k <= r.groups then Item (back r f (Nth k)) else (r.pos <- start; Item (chars f (escape ~in_class:false r)))
  | _ -> r.pos <- start; Item (chars f (escape ~in_class:false r))

(* after ( *)
and parenthesis r f =
  let ahead wanted = Item (Ahead { wanted; node = group r { f with aside = true } }) in
  let behind wanted = Item (Behind { wanted; nodes = List.map (fun node -> (width node, node)) (ways r { f with aside = true }) }) in
  if is_at r "*" then refuse "(* is not supported"
  else if not (accept r "?") then if f.plain then Item (group r f) else capture r f None
  else if accept r ":" then Item (group r f)
  else if accept r ">" then Item (Atomic (group r f))
  else if accept r "=" then ahead true
  else if accept r "!" then ahead false
  else if accept r "<=" then behind true
  else if accept r "<!" then behind false
  else if accept r "P=" then Item (back r f (Named (name r ")")))
  else if accept r "P<" || accept r "<" then capture r f (Some (name r ">"))
  else if accept r "'" then capture r f (Some (name r "'"))
  else
    let f = flags r f in
    if accept r ":" then Item (group r f) else (expect r ")"; Setting f)

and capture r f name =
  r.groups <- r.groups + 1;
  let g = r.groups in
  let call name =
    if List.mem_assoc name r.names && not f.twice then refuse "two groups are called %s" name;
    r.names <- (name, g) :: r.names
  in
  Option.iter call name;
  Item (Group (g, group r f))

(* up to the closing parenthesis *)
and ways r f =
  r.depth <- r.depth + 1;
  if r.depth > 250 then refuse "too many parentheses in each other";
  let nodes = alternatives r f [] in
  expect r ")";
  r.depth <- r.depth - 1;
  nodes

and group r f = alt (ways r f)

let parse ~options src =
  if String.length src > 32764 then refuse "it has more than 32764 bytes";
  if not (String.is_valid_utf_8 src) then refuse "it is not UTF-8";
  let r = { src; unicode = false; pos = 0; quoted = false; depth = 0; groups = 0; names = []; wanted = [] } in
  let rec verbs r = if accept r "(*UCP)" then verbs { r with unicode = true } else if accept r "(*UTF)" then verbs r else r in
  let r = verbs r and has = String.contains options in
  let nodes = alternatives r { i = has 'i'; m = has 'm'; s = has 's'; x = has 'x'; xx = false; plain = false; lazily = false; twice = false; aside = false } [] in
  if not (ended r) then refuse "unmatched )";
  let known = function Nth k -> k >= 1 && k <= r.groups | Named name -> List.mem_assoc name r.names in
  if not (List.for_all known r.wanted) then refuse "a reference to a group that is not there";
  { node = alt nodes; groups = r.groups; names = List.rev r.names; refers = r.wanted <> [] }
