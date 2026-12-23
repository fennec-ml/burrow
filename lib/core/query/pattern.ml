type chars = (int * int) list (* ranges of code points: sorted, apart *)

type node =
  | Chars of chars
  | Seq of node list
  | Alt of node list
  | Repeat of { node : node; min : int; max : int; greedy : bool }
  | Group of int * node
  | Line_start
  | Line_end
  | Text_start
  | Text_end
  | Last_line_end (* the end, or before a final newline *)
  | Boundary of bool
  | Look of { ahead : bool; wanted : bool; node : node }
  | Back of int

let refuse fmt = Refused.refuse 51091 ("Regular expression is invalid: " ^^ fmt)

(* ---- sets of characters --------------------------------------------------- *)

let last = 0x10ffff

let normal ranges =
  let rec merge = function
    | (a, b) :: (c, d) :: rest when c <= b + 1 -> merge ((a, max b d) :: rest)
    | r :: rest -> r :: merge rest
    | [] -> []
  in
  merge (List.sort compare ranges)

let complement ranges =
  let rec go from = function
    | [] -> if from <= last then [ (from, last) ] else []
    | (a, b) :: rest -> if a > from then (from, a - 1) :: go (b + 1) rest else go (b + 1) rest
  in
  go 0 (normal ranges)

let digit = [ (48, 57) ]
let word = [ (48, 57); (65, 90); (95, 95); (97, 122) ]
let space = [ (9, 13); (32, 32) ]

(* the letter's other case, for the alphabets where that is a rule and not a table *)
let other_case c =
  let within a b = c >= a && c <= b in
  if within 65 90 || (within 0xc0 0xde && c <> 0xd7) || (within 0x391 0x3a9 && c <> 0x3a2) || within 0x410 0x42f then c + 32
  else if within 97 122 || (within 0xe0 0xfe && c <> 0xf7) || (within 0x3b1 0x3c9 && c <> 0x3c2) || within 0x430 0x44f then c - 32
  else if within 0x400 0x40f then c + 80
  else if within 0x450 0x45f then c - 80
  else if (within 0x100 0x137 && not (within 0x130 0x131)) || within 0x14a 0x177 || within 0x460 0x481 || within 0x48a 0x4bf || within 0x4d0 0x52f
  then c lxor 1
  else if within 0x139 0x148 || within 0x179 0x17e then if c land 1 = 1 then c + 1 else c - 1
  else c

let any_case ranges =
  let extra = ref [] in
  List.iter
    (fun (a, b) ->
      for c = a to min b 0x52f do
        let d = other_case c in
        if d <> c then extra := (d, d) :: !extra
      done)
    ranges;
  normal (!extra @ ranges)

let posix name =
  match name with
  | "alpha" -> [ (65, 90); (97, 122) ]
  | "digit" -> digit
  | "alnum" -> [ (48, 57); (65, 90); (97, 122) ]
  | "upper" -> [ (65, 90) ]
  | "lower" -> [ (97, 122) ]
  | "space" -> space
  | "blank" -> [ (9, 9); (32, 32) ]
  | "punct" -> [ (33, 47); (58, 64); (91, 96); (123, 126) ]
  | "cntrl" -> [ (0, 31); (127, 127) ]
  | "graph" -> [ (33, 126) ]
  | "print" -> [ (32, 126) ]
  | "xdigit" -> [ (48, 57); (65, 70); (97, 102) ]
  | "word" -> word
  | _ -> refuse "unknown class [:%s:]" name

(* ---- reading ---------------------------------------------------------------- *)

type flags = { i : bool; m : bool; s : bool; x : bool }

(* a code point and where the next one starts; a stray byte stands for itself *)
let code_at s i =
  let d = String.get_utf_8_uchar s i in
  if Uchar.utf_decode_is_valid d then (Uchar.to_int (Uchar.utf_decode_uchar d), i + Uchar.utf_decode_length d)
  else (Char.code s.[i], i + 1)

let parse flags src =
  let n = String.length src in
  let pos = ref 0 and groups = ref 0 and names = ref [] in
  let peek () = if !pos < n then src.[!pos] else '\000' in
  let at s = !pos + String.length s <= n && String.sub src !pos (String.length s) = s in
  let accept s = at s && (pos := !pos + String.length s; true) in
  let until c =
    match String.index_from_opt src !pos c with
    | Some e ->
      let s = String.sub src !pos (e - !pos) in
      pos := e + 1;
      s
    | None -> refuse "missing %c" c
  in
  let number s = match int_of_string_opt s with Some n -> n | None -> refuse "bad number %s" s in
  let hex () =
    if accept "{" then number ("0x" ^ until '}')
    else begin
      let start = !pos in
      while !pos < min n (start + 2) && (match peek () with '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false) do incr pos done;
      if !pos = start then 0 else number ("0x" ^ String.sub src start (!pos - start))
    end
  in
  (* after a backslash, what means the same inside a class and out *)
  let escape c =
    match c with
    | 'd' -> digit
    | 'D' -> complement digit
    | 'w' -> word
    | 'W' -> complement word
    | 's' -> space
    | 'S' -> complement space
    | 'h' -> [ (9, 9); (32, 32); (0xa0, 0xa0) ]
    | 'v' -> [ (10, 13); (0x85, 0x85); (0x2028, 0x2029) ]
    | 'n' -> [ (10, 10) ]
    | 't' -> [ (9, 9) ]
    | 'r' -> [ (13, 13) ]
    | 'f' -> [ (12, 12) ]
    | 'a' -> [ (7, 7) ]
    | 'e' -> [ (27, 27) ]
    | '0' -> [ (0, 0) ]
    | 'x' -> let c = hex () in [ (c, c) ]
    | 'a' .. 'z' | 'A' .. 'Z' -> refuse "\\%c is not supported" c
    | c -> [ (Char.code c, Char.code c) ]
  in
  let next () =
    let c, after = code_at src !pos in
    pos := after;
    c
  in
  let chars flags set = Chars (if flags.i then any_case set else normal set) in
  let class_ flags =
    let negative = accept "^" in
    let item () =
      if accept "[:" then begin
        let negative = accept "^" in
        let name = until ':' in
        if not (accept "]") then refuse "bad class name";
        `Set (if negative then complement (posix name) else posix name)
      end
      else if accept "\\" then begin
        if !pos >= n then refuse "\\ at the end";
        if accept "b" then `One 8
        else if Char.code (peek ()) >= 128 then `One (next ())
        else
          let c = peek () in
          incr pos;
          match escape c with [ (a, b) ] when a = b -> `One a | set -> `Set set
      end
      else `One (next ())
    in
    let rec items first acc =
      if !pos >= n then refuse "missing ]"
      else if peek () = ']' && not first then (incr pos; acc)
      else
        match item () with
        | `Set s -> items false (s @ acc)
        | `One a ->
          if peek () = '-' && !pos + 1 < n && src.[!pos + 1] <> ']' then begin
            incr pos;
            match item () with
            | `One b when b >= a -> items false ((a, b) :: acc)
            | `One _ -> refuse "range out of order"
            | `Set s -> items false ((a, a) :: (45, 45) :: s @ acc)
          end
          else items false ((a, a) :: acc)
    in
    let set = items true [] in
    let set = if flags.i then any_case set else normal set in
    Chars (if negative then complement set else set)
  in
  let quantified node =
    let bounds =
      match peek () with
      | '*' -> incr pos; Some (0, max_int)
      | '+' -> incr pos; Some (1, max_int)
      | '?' -> incr pos; Some (0, 1)
      | '{' -> (
        let start = !pos in
        incr pos;
        let count () =
          let from = !pos in
          while (match peek () with '0' .. '9' -> true | _ -> false) do incr pos done;
          if !pos = from then None else Some (number (String.sub src from (!pos - from)))
        in
        let min = count () in
        let comma = accept "," in
        let max = if comma then count () else min in
        match min with
        | Some a when accept "}" ->
          let b = Option.value ~default:max_int max in
          if b < a then refuse "{%d,%d} is out of order" a b;
          if a > 1000 || (b <> max_int && b > 1000) then refuse "{%d,} is too large" a;
          Some (a, b)
        | _ -> pos := start; None)
      | _ -> None
    in
    match bounds with
    | None -> node
    | Some (min, max) ->
      (match node with
       | Line_start | Line_end | Text_start | Text_end | Last_line_end | Boundary _ -> refuse "nothing to repeat"
       | _ -> ());
      let greedy = not (accept "?") in
      if accept "+" then refuse "possessive quantifiers are not supported";
      Repeat { node; min; max; greedy }
  in
  let rec alternatives flags =
    let rec more acc = if accept "|" then more (sequence flags :: acc) else List.rev acc in
    match more [ sequence flags ] with [ one ] -> one | many -> Alt many
  and sequence flags =
    let flags = ref flags in
    let rec go acc =
      if !pos >= n || peek () = '|' || peek () = ')' then Seq (List.rev acc)
      else if !flags.x && (match peek () with ' ' | '\t' | '\n' | '\r' -> true | _ -> false) then (incr pos; go acc)
      else if !flags.x && peek () = '#' then begin
        pos := (match String.index_from_opt src !pos '\n' with Some e -> e + 1 | None -> n);
        go acc
      end
      else if at "{" && (match quantified (Seq []) with Repeat _ -> true | _ -> false) then refuse "nothing to repeat"
      else match atom flags with Some node -> go (quantified node :: acc) | None -> go acc
    in
    go []
  and group flags =
    let node = alternatives flags in
    if not (accept ")") then refuse "missing )";
    node
  and capture flags name =
    incr groups;
    let index = !groups in
    Option.iter (fun name -> names := (name, index) :: !names) name;
    Some (Group (index, group flags))
  and atom flags =
    let c = next () in
    let f = !flags in
    match Char.unsafe_chr (c land 255) with
    | _ when c > 127 -> Some (chars f [ (c, c) ])
    | '.' -> Some (Chars (if f.s then [ (0, last) ] else complement [ (10, 10) ]))
    | '^' -> Some (if f.m then Line_start else Text_start)
    | '$' -> Some (if f.m then Line_end else Last_line_end)
    | '[' -> Some (class_ f)
    | '(' ->
      if accept "?:" then Some (group f)
      else if accept "?=" then Some (Look { ahead = true; wanted = true; node = group f })
      else if accept "?!" then Some (Look { ahead = true; wanted = false; node = group f })
      else if accept "?<=" then Some (Look { ahead = false; wanted = true; node = group f })
      else if accept "?<!" then Some (Look { ahead = false; wanted = false; node = group f })
      else if accept "?P<" || accept "?<" then capture f (Some (until '>'))
      else if accept "?#" then (ignore (until ')'); None)
      else if accept "?" then begin
        let on = ref true and f = ref f in
        let rec letters () =
          let c = peek () in
          incr pos;
          let set = !on in
          match c with
          | 'i' -> f := { !f with i = set }; letters ()
          | 'm' -> f := { !f with m = set }; letters ()
          | 's' -> f := { !f with s = set }; letters ()
          | 'x' -> f := { !f with x = set }; letters ()
          | '-' -> on := false; letters ()
          | ')' -> flags := !f; None
          | ':' -> Some (group !f)
          | _ -> refuse "unknown group"
        in
        letters ()
      end
      else capture f None
    | '\\' -> (
      if !pos >= n then refuse "\\ at the end";
      if Char.code (peek ()) >= 128 then let c = next () in Some (chars f [ (c, c) ])
      else
        let c = peek () in
        incr pos;
        match c with
        | 'b' -> Some (Boundary true)
        | 'B' -> Some (Boundary false)
        | 'A' -> Some Text_start
        | 'z' -> Some Text_end
        | 'Z' -> Some Last_line_end
        | 'Q' ->
          let rec literal acc =
            if !pos >= n || accept "\\E" then Some (Seq (List.rev acc))
            else let c = next () in literal (chars f [ (c, c) ] :: acc)
          in
          literal []
        | 'E' -> None
        | 'R' -> Some (Alt [ Seq [ Chars [ (13, 13) ]; Chars [ (10, 10) ] ]; Chars [ (10, 13) ] ])
        | '1' .. '9' -> Some (Back (Char.code c - 48))
        | 'k' -> (
          ignore (accept "<" || accept "{" || accept "'");
          let start = !pos in
          while (match peek () with '>' | '}' | '\'' | '\000' -> false | _ -> true) do incr pos done;
          let name = String.sub src start (!pos - start) in
          incr pos;
          match List.assoc_opt name !names with Some i -> Some (Back i) | None -> refuse "no group %s" name)
        | c -> Some (chars f (escape c)))
    | '*' | '+' | '?' -> refuse "nothing to repeat"
    | _ -> Some (chars f [ (c, c) ])
  in
  let node = alternatives flags in
  if !pos < n then refuse "unmatched )";
  let rec check = function
    | Back i -> if i > !groups then refuse "no group %d" i
    | Seq l | Alt l -> List.iter check l
    | Repeat { node; _ } | Group (_, node) | Look { node; _ } -> check node
    | _ -> ()
  in
  check node;
  (node, !groups)

(* ---- in linear time, by Re -------------------------------------------------- *)

let rec linear = function
  | Boundary _ | Look _ | Back _ -> false
  | Seq l | Alt l -> List.for_all linear l
  | Repeat { node; _ } | Group (_, node) -> linear node
  | _ -> true

let encode c =
  let b = Buffer.create 4 in
  Buffer.add_utf_8_uchar b (if Uchar.is_valid c then Uchar.of_int c else Uchar.rep);
  Buffer.contents b

(* the byte sequences of the code points from [a] to [b], which encode to the same length *)
let bytes a b =
  let a = encode a and b = encode b in
  let n = String.length a in
  let continuation = Re.rg '\x80' '\xbf' in
  let any k = List.init (n - k) (fun _ -> continuation) in
  let all c s k = String.for_all (Char.equal c) (String.sub s k (n - k)) in
  let rec go a b k =
    if k = n - 1 then Re.rg a.[k] b.[k]
    else if a.[k] = b.[k] then Re.seq [ Re.char a.[k]; go a b (k + 1) ]
    else
      let low = all '\x80' a (k + 1) and high = all '\xbf' b (k + 1) in
      let first = if low then a.[k] else Char.chr (Char.code a.[k] + 1) in
      let final = if high then b.[k] else Char.chr (Char.code b.[k] - 1) in
      let fill c = String.make n c in
      Re.alt
        ((if low then [] else [ Re.seq [ Re.char a.[k]; go a (fill '\xbf') (k + 1) ] ])
        @ (if first <= final then [ Re.seq (Re.rg first final :: any (k + 1)) ] else [])
        @ if high then [] else [ Re.seq [ Re.char b.[k]; go (fill '\x80') b (k + 1) ] ])
  in
  go a b 0

let set_to_re ranges =
  let split (a, b) =
    List.filter_map
      (fun (lo, hi) -> if a <= hi && b >= lo then Some (max a lo, min b hi) else None)
      [ (0, 0x7f); (0x80, 0x7ff); (0x800, 0xd7ff); (0xe000, 0xffff); (0x10000, last) ]
  in
  let ascii, wide = List.partition (fun (_, b) -> b < 128) (List.concat_map split ranges) in
  let ascii = List.map (fun (a, b) -> Re.rg (Char.chr a) (Char.chr b)) ascii in
  match (ascii, List.map (fun (a, b) -> bytes a b) wide) with
  | [], [] -> Re.empty
  | ascii, [] -> Re.alt ascii
  | ascii, wide -> Re.alt (Re.alt ascii :: wide)

let rec to_re = function
  | Chars set -> set_to_re set
  | Seq l -> Re.seq (List.map to_re l)
  | Alt l -> Re.alt (List.map to_re l)
  | Repeat { node; min; max; greedy } ->
    let r = Re.repn (to_re node) min (if max = max_int then None else Some max) in
    if greedy then Re.greedy r else Re.non_greedy r
  | Group (_, node) -> Re.group (to_re node)
  | Line_start -> Re.bol
  | Line_end -> Re.eol
  | Text_start -> Re.bos
  | Text_end -> Re.eos
  | Last_line_end -> Re.leol
  | Boundary _ | Look _ | Back _ -> assert false

(* ---- by backtracking -------------------------------------------------------- *)

let rec inside c = function [] -> false | (a, b) :: rest -> c <= b && (c >= a || inside c rest) || (c > b && inside c rest)
let limit = 2_000_000

let backtrack node groups s from =
  let n = String.length s in
  let steps = ref 0 in
  let caps = Array.make (groups + 1) (-1, -1) in
  let is_word i = i >= 0 && i < n && match s.[i] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false in
  let one set i = if i >= n then -1 else let c, after = code_at s i in if inside c set then after else -1 in
  let rec go node i k =
    incr steps;
    if !steps > limit then Refused.refuse 51156 "Regular expression took too long";
    match node with
    | Chars set -> ( match one set i with -1 -> false | j -> k j)
    | Seq l -> seq l i k
    | Alt l -> List.exists (fun node -> go node i k) l
    | Group (g, node) ->
      let before = caps.(g) in
      go node i (fun j ->
          let inner = caps.(g) in
          caps.(g) <- (i, j);
          k j || (caps.(g) <- inner; false))
      || (caps.(g) <- before; false)
    | Line_start -> (i = 0 || s.[i - 1] = '\n') && k i
    | Line_end -> (i = n || s.[i] = '\n') && k i
    | Text_start -> i = 0 && k i
    | Text_end -> i = n && k i
    | Last_line_end -> (i = n || (i = n - 1 && s.[i] = '\n')) && k i
    | Boundary wanted -> (is_word (i - 1) <> is_word i) = wanted && k i
    | Look { ahead = true; wanted; node } -> go node i (fun _ -> true) = wanted && k i
    | Look { ahead = false; wanted; node } ->
      let rec from j = j >= 0 && (go node j (fun e -> e = i) || from (j - 1)) in
      from i = wanted && k i
    | Back g -> (
      match caps.(g) with
      | -1, _ -> false
      | a, b -> i + b - a <= n && String.sub s a (b - a) = String.sub s i (b - a) && k (i + b - a))
    | Repeat { node = Chars set; min; max; greedy = true } ->
      (* without recursion, for this one runs along the text *)
      let rec forward count j = if count = max then (count, j) else match one set j with -1 -> (count, j) | e -> forward (count + 1) e in
      let count, stop = forward 0 i in
      let rec back count j =
        count >= min && (k j || (count > min && back (count - 1) (previous j)))
      and previous j =
        let rec lead j = if j > i && Char.code s.[j] land 0xc0 = 0x80 then lead (j - 1) else j in
        lead (j - 1)
      in
      back count stop
    | Repeat { node; min; max; greedy } ->
      let rec times count i =
        let again () = count < max && go node i (fun j -> (j > i || count < min) && times (count + 1) j) in
        if count < min then again () else if greedy then again () || k i else k i || again ()
      in
      times 0 i
  and seq l i k = match l with [] -> k i | node :: rest -> go node i (fun j -> seq rest j k) in
  let rec start i =
    if i > n then None
    else if go node i (fun j -> caps.(0) <- (i, j); true) then Some caps
    else start (if i < n then snd (code_at s i) else i + 1)
  in
  start from

(* ---- -------------------------------------------------------------------------- *)

type plain = { text : string; at_start : bool }

(* lib/raw reads the first three from C *)
type t = { pattern : string; options : string; plain : plain option; run : [ `Re of Re.re | `Backtrack of node * int ]; prefix : (string * bool) option }

(* a pattern without anything special is a text to look for *)
let plain_of node =
  let b = Buffer.create 16 in
  let rec go = function Chars [ (c, d) ] when c = d -> Buffer.add_string b (encode c); true | Seq l -> List.for_all go l | _ -> false in
  let at_start, node = match node with Seq (Text_start :: rest) -> (true, Seq rest) | n -> (false, n) in
  if go node then Some { text = Buffer.contents b; at_start } else None

let found { text; at_start } s =
  let n = String.length text in
  let last = if at_start then min 0 (String.length s - n) else String.length s - n in
  let rec here i j = j = n || (String.unsafe_get s (i + j) = String.unsafe_get text j && here i (j + 1)) in
  let rec from i = i <= last && (here i 0 || from (i + 1)) in
  from 0

(* the letters every match begins with, and whether they are all that is asked *)
let prefix_of = function
  | Seq (Text_start :: rest) ->
    let b = Buffer.create 16 in
    let rec go = function
      | [] -> true
      | Chars [ (c, d) ] :: rest when c = d -> Buffer.add_string b (encode c); go rest
      | Seq inner :: rest -> go (inner @ rest)
      | _ -> false
    in
    let all = go rest in
    if Buffer.length b = 0 then None else Some (Buffer.contents b, all)
  | _ -> None

let compile ?(options = "") pattern =
  String.iter (function 'i' | 'm' | 's' | 'x' | 'u' -> () | c -> Refused.refuse 51108 "invalid flag in regex options: %c" c) options;
  if String.contains pattern '\000' then Refused.refuse 51109 "Regular expression cannot contain a null byte";
  let has = String.contains options in
  let node, groups = parse { i = has 'i'; m = has 'm'; s = has 's'; x = has 'x' } pattern in
  let run = if linear node then `Re (Re.compile (to_re node)) else `Backtrack (node, groups) in
  { pattern; options; plain = plain_of node; run; prefix = prefix_of node }

let source t = (t.pattern, t.options)
let prefix t = t.prefix

let matches t s =
  match t with
  | { plain = Some text; _ } -> found text s
  | { run = `Re re; _ } -> Re.execp re s
  | { run = `Backtrack (node, groups); _ } -> backtrack node groups s 0 <> None

let exec t ~from s =
  match t.run with
  | `Backtrack (node, groups) -> backtrack node groups s from
  | `Re re -> Option.map Re.Group.all_offset (Re.exec_opt ~pos:from re s)
