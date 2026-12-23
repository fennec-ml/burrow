(* ---- characters -------------------------------------------------------------- *)

let yes = '\001'
let no = '\000'

(* A set, made for asking: [leads] says of each byte whether a character begins with it, and [turns] where the set begins and where it
   ends, one after the other. *)
type chars = { leads : string; turns : int array }

let leads set =
  let lead c = if c < 0x80 then c else if c < 0x800 then 0xc0 lor (c lsr 6) else if c < 0x10000 then 0xe0 lor (c lsr 12) else 0xf0 lor (c lsr 18) in
  let table = Bytes.make 256 no in
  List.iter (fun (a, b) -> Bytes.fill table (lead a) (lead b - lead a + 1) yes) set;
  Bytes.fill table 0x80 0x40 no;
  Bytes.unsafe_to_string table

let chars set = { leads = leads set; turns = Array.of_list (List.concat_map (fun (a, b) -> [ a; b + 1 ]) set) }
let allows leads text i = String.unsafe_get leads (Char.code (String.unsafe_get text i)) <> no
let rec skip leads text n i = if i < n && not (allows leads text i) then skip leads text n (i + 1) else i

(* [c] is not before the turn [low], but before [high] *)
let rec has turns c low high =
  if high - low = 1 then low land 1 = 0
  else
    let middle = (low + high) asr 1 in
    if c < turns.(middle) then has turns c low middle else has turns c middle high

let decoded d = Uchar.to_int (Uchar.utf_decode_uchar d)

(* the position after as many of [chars] as there are, up to [most], or -1 if there are less than [least] *)
let rec many chars text n i least most =
  if i >= n || most = 0 || not (allows chars.leads text i) then if least > 0 then -1 else i
  else if String.unsafe_get text i < '\128' then many chars text n (i + 1) (least - 1) (most - 1)
  else
    let d = String.get_utf_8_uchar text i in
    if has chars.turns (decoded d) (-1) (Array.length chars.turns) then many chars text n (i + Uchar.utf_decode_length d) (least - 1) (most - 1)
    else if least > 0 then -1
    else i

(* [count] characters before *)
let rec before text i count =
  if count = 0 then i else if i = 0 then -1 else before text (i - 1) (if Char.code text.[i - 1] land 0xc0 = 0x80 then count else count - 1)

let rec stands s n k text i = k = n || (String.unsafe_get text (i + k) = String.unsafe_get s k && stands s n (k + 1) text i)

(* the position after a repetition of what is from [a] to [b], or -1 *)
let rec repeated ~any_case text a b i =
  if a = b then i
  else if i >= String.length text then -1
  else
    let c = String.get_utf_8_uchar text a and d = String.get_utf_8_uchar text i in
    if decoded c = decoded d || (any_case && Letters.small (decoded c) = Letters.small (decoded d)) then
      repeated ~any_case text (a + Uchar.utf_decode_length c) b (i + Uchar.utf_decode_length d)
    else -1

(* ---- a pattern as steps -------------------------------------------------------- *)

(* A step says by its number which one comes next, and its [leads] with which bytes the text can go on there. *)
type step =
  | Matched
  | One of { chars : chars; next : int }
  | Text of { text : string; next : int }
  | Back of { groups : int list; any_case : bool; next : int }  (* a group is named by where its numbers are in the memory *)
  | At of { place : Regex.place; next : int }
  | Edge of { wanted : bool; word : chars; next : int }
  | Before of { count : int; next : int }  (* so many characters back *)
  | Keep of { next : int }
  | Open of { group : int; next : int }
  | Close of { group : int; next : int }
  | Try of { first : int; first_leads : string; second : int; second_leads : string }
  | Aside of { kind : aside; inner : int; next : int }
  (* A loop over single characters takes as many as it can, and then [Fewer], or as few as it must, and then [More]. *)
  | Many of { chars : chars; loop : int; min : int; max : int; free : bool; greedy : bool; rest : int }
  | Fewer of { next : int; next_leads : string }
  | More of { chars : chars; next : int; next_leads : string }
  (* Any other: [Enter] begins it, and [Loop] decides whether to go on to another [Turn], which ends in the [Loop] again. *)
  | Enter of { loop : int; next : int }
  | Loop of { loop : int; min : int; max : int; memo : int; turn : int; next : int; choice : int }
  | Turn of { loop : int; next : int }

and aside = Only_way | Look of bool

type builder = {
  regex : Regex.t;
  mutable steps : step array;
  mutable firsts : Letters.set array;  (* with which characters the text can go on at each step *)
  mutable count : int;
  mutable numbers : int;  (* that a match has to remember: see [run] *)
  mutable memos : int;
}

let all = [ (0, Letters.last) ]
let newline = [ (10, 10) ]

let add b first step =
  if b.count = Array.length b.steps then begin
    b.steps <- Array.append b.steps (Array.make (b.count + 8) Matched);
    b.firsts <- Array.append b.firsts (Array.make (b.count + 8) all)
  end;
  b.steps.(b.count) <- step;
  b.firsts.(b.count) <- first;
  b.count <- b.count + 1;
  b.count - 1

let try_ b first second =
  let set = Letters.normal (b.firsts.(first) @ b.firsts.(second)) in
  add b set (Try { first; first_leads = leads b.firsts.(first); second; second_leads = leads b.firsts.(second) })

let loop b =
  b.numbers <- b.numbers + 2;
  b.numbers - 2

(* The step with which [node] begins, if [next] comes after it. [free] says that whether [next] matches depends on nothing but the
   position. Then what has failed once fails again, which keeps the time in bounds: (a+)+$ would try two ways for each letter. *)
let rec build b ~free (node : Regex.node) next =
  let first = b.firsts.(next) in
  match node with
  | Chars set -> add b set (One { chars = chars set; next })
  | Text text -> let c = decoded (String.get_utf_8_uchar text 0) in add b [ (c, c) ] (Text { text; next })
  | Seq nodes -> List.fold_left (fun next node -> build b ~free node next) next (List.rev nodes)
  | Alt nodes -> alternatives b (List.map (fun node -> build b ~free node next) nodes)
  | Group (group, node) ->
    let group = 3 * (group - 1) in
    let inner = build b ~free node (add b first (Close { group; next })) in
    add b b.firsts.(inner) (Open { group; next = inner })
  | Back { group; any_case } ->
    let groups = match group with Nth g -> [ g ] | Named name -> List.filter_map (fun (n, g) -> if n = name then Some g else None) b.regex.names in
    add b all (Back { groups = List.map (fun g -> 3 * (g - 1)) groups; any_case; next })
  | At place -> add b (match place with Last | Line_end -> newline | End -> [] | _ -> first) (At { place; next })
  | Edge { wanted; word } -> add b first (Edge { wanted; word = chars word; next })
  | Keep -> add b first (Keep { next })
  | Atomic node -> let inner = build b ~free:false node 0 in add b b.firsts.(inner) (Aside { kind = Only_way; inner; next })
  | Ahead { wanted; node } -> add b first (Aside { kind = Look wanted; inner = build b ~free:false node 0; next })
  | Behind { wanted; nodes } ->
    let inner = alternatives b (List.map (fun (count, node) -> let next = build b ~free:false node 0 in add b all (Before { count; next })) nodes) in
    add b first (Aside { kind = Look wanted; inner; next })
  | Repeat { node; min = 1; max = 1; _ } -> build b ~free node next
  | Repeat { node = Chars set; min; max; greedy } ->
    let chars = chars set and next_leads = leads first and either = Letters.normal (set @ first) in
    let rest = add b either (if greedy then Fewer { next; next_leads } else More { chars; next; next_leads }) in
    add b (if min > 0 then set else either) (Many { chars; loop = loop b; min; max; free = free && max = Regex.unlimited; greedy; rest })
  | Repeat { node; min = 0; max = 1; greedy } -> let once = build b ~free node next in if greedy then try_ b once next else try_ b next once
  | Repeat { node; min; max; greedy } ->
    let free = free && min <= 1 && max = Regex.unlimited in
    let loop = loop b in
    let head = add b all Matched in
    let turn = let inner = build b ~free node head in add b b.firsts.(inner) (Turn { loop; next = inner }) in
    let choice = if greedy then try_ b turn next else try_ b next turn in
    let memo = if free then (b.memos <- b.memos + 1; b.memos - 1) else -1 in
    b.steps.(head) <- Loop { loop; min; max; memo; turn; next; choice };
    add b (if min > 0 then b.firsts.(turn) else b.firsts.(choice)) (Enter { loop; next = head })

and alternatives b ways =
  let ways = List.rev ways in
  List.fold_left (fun second first -> try_ b first second) (List.hd ways) (List.tl ways)

(* ---- a match -------------------------------------------------------------------- *)

type run = {
  steps : step array;
  text : string;
  length : int;
  from : int;
  mutable start : int;  (* where the match begins *)
  memos : int;
  mutable memory : int array;
      (* First three numbers of each group: where it begins, where it ends, and where the one began that is not at its end yet; -1
         for nowhere. Then two of each loop: where the last turn began and how many there were, or for one over characters from
         where to where the rest has failed. Then, three by three, what to do when something fails, the last first. *)
  mutable top : int;
  mutable base : int;
  mutable extra : int;  (* for [Fewer] the least position, for [More] how many characters more it may take *)
  mutable left : int;  (* how many steps may still be done *)
  mutable rest : int;  (* how many there are to be when others go on next *)
  mutable failed : Bytes.t;  (* where which loop is known to fail; made only for a match that takes long *)
}

let patience = 10_000_000

(* What to do is to try a step at a position, with [extra]; or to put back two numbers, for which it is -1 minus their place; or: *)
let lost = min_int  (* to note that a loop fails *)
let kept = min_int + 1  (* to put back the start *)

let make_room r =
  if r.left < 0 then Refused.refuse 51156 "Regular expression took too long";
  r.rest <- max 0 (r.left - 5_000);
  Pace.now ()

let spend r steps =
  r.left <- r.left - steps;
  if r.left < r.rest then make_room r

let push r a b c =
  let top = r.top in
  if top + 3 > Array.length r.memory then r.memory <- Array.append r.memory (Array.make (top + 30) 0);
  r.memory.(top) <- a;
  r.memory.(top + 1) <- b;
  r.memory.(top + 2) <- c;
  r.top <- top + 3

(* two numbers are about to change *)
let save r at = push r (-1 - at) r.memory.(at) r.memory.(at + 1)

(* what the entry above the top says *)
let put_back r =
  let what = r.memory.(r.top) and a = r.memory.(r.top + 1) in
  if what = lost then Bytes.set r.failed a yes
  else if what = kept then r.start <- a
  else (r.memory.(-1 - what) <- a; r.memory.(-what) <- r.memory.(r.top + 2))

let undo r top =
  while r.top > top do
    r.top <- r.top - 3;
    if r.memory.(r.top) < 0 then put_back r
  done

(* what was put aside since [top] is not tried any more, but numbers will still have to be put back *)
let forget r top =
  let kept = ref top and at = ref top in
  while !at < r.top do
    if r.memory.(!at) < 0 then (Array.blit r.memory !at r.memory !kept 3; kept := !kept + 3);
    at := !at + 3
  done;
  r.top <- !kept

let holds r (place : Regex.place) i =
  let n = r.length in
  match place with
  | Start -> i = 0
  | From -> i = r.from
  | End -> i = n
  | Last -> i = n || (i = n - 1 && r.text.[i] = '\n')
  | Line_start -> i = 0 || (i < n && r.text.[i - 1] = '\n')
  | Line_end -> i = n || r.text.[i] = '\n'

let is_edge word text n i =
  let at i = many word text n i 1 1 >= 0 in
  (i > 0 && at (before text i 1)) <> at i

(* the last position from [i] down to [least] where the text can go on, or one before *)
let rec downwards leads text n i least = if i < least || i >= n || allows leads text i then i else downwards leads text n (i - 1) least

let fail = -1

(* Goes on with a step at a position, until it knows where the match ends, or that there is none: then it returns -1. *)
let rec go r step i =
  if step < 0 then begin
    let top = r.top - 3 in
    if top < r.base then -1
    else begin
      r.top <- top;
      let what = r.memory.(top) in
      if what >= 0 then (r.extra <- r.memory.(top + 2); go r what r.memory.(top + 1)) else (put_back r; go r fail 0)
    end
  end
  else
    let text = r.text and n = r.length in
    match r.steps.(step) with
    | Matched -> i
    | One { chars; next } -> let j = many chars text n i 1 1 in go r (if j < 0 then fail else next) j
    | Text { text = t; next } ->
      let length = String.length t in
      if i + length <= n && stands t length 0 text i then go r next (i + length) else go r fail 0
    | Back { groups; any_case; next } -> (
      match List.find_opt (fun g -> r.memory.(g) >= 0) groups with
      | None -> go r fail 0
      | Some g -> let j = repeated ~any_case text r.memory.(g) r.memory.(g + 1) i in go r (if j < 0 then fail else next) j)
    | At { place; next } -> go r (if holds r place i then next else fail) i
    | Edge { wanted; word; next } -> go r (if is_edge word text n i = wanted then next else fail) i
    | Before { count; next } -> let j = before text i count in go r (if j < 0 then fail else next) j
    | Keep { next } -> push r kept r.start 0; r.start <- i; go r next i
    | Open { group; next } -> save r (group + 1); r.memory.(group + 2) <- i; go r next i
    | Close { group; next } ->
      save r group;
      r.memory.(group) <- r.memory.(group + 2);
      r.memory.(group + 1) <- i;
      go r next i
    | Try { first; first_leads; second; second_leads } ->
      if i < n && not (allows first_leads text i) then go r second i
      else begin
        spend r 1;
        if i >= n || allows second_leads text i then push r second i 0;
        go r first i
      end
    | Aside { kind; inner; next } ->
      let base = r.base and top = r.top in
      r.base <- top;
      let j = go r inner i in
      r.base <- base;
      if kind = Look false then (undo r top; go r (if j < 0 then next else fail) i)
      else (forget r top; go r (if j < 0 then fail else next) (if kind = Only_way then j else i))
    | Many { chars; loop; min; max; free; greedy; rest } ->
      let least = many chars text n i min min in
      if least < 0 || (free && least >= r.memory.(loop) && least <= r.memory.(loop + 1)) then go r fail 0
      else begin
        let most = if greedy || free then many chars text n least 0 (max - min) else least in
        spend r (most - least);
        if free && most > least then push r (-1 - loop) least most;
        r.extra <- (if greedy then least else max - min);
        go r rest (if greedy then most else least)
      end
    | Fewer { next; next_leads } ->
      let least = r.extra in
      let i = downwards next_leads text n i least in
      if i > least then push r step (i - 1) least;
      go r (if i < least then fail else next) i
    | More { chars; next; next_leads } ->
      spend r 1;
      let left = r.extra in
      let j = if left > 0 then many chars text n i 1 1 else -1 in
      if j >= 0 then push r step j (left - 1);
      go r (if i >= n || allows next_leads text i then next else fail) i
    | Enter { loop; next } ->
      save r loop;
      r.memory.(loop) <- -1;
      r.memory.(loop + 1) <- 0;
      go r next i
    | Turn { loop; next } ->
      spend r 1;
      save r loop;
      r.memory.(loop) <- i;
      r.memory.(loop + 1) <- r.memory.(loop + 1) + 1;
      go r next i
    | Loop { loop; min; max; memo; turn; next; choice } ->
      let count = r.memory.(loop + 1) in
      if count < min then go r turn i
      else if count >= max || (max = Regex.unlimited && r.memory.(loop) = i) then go r next i
      else if memo < 0 || r.left > patience + (14 * n) then go r choice i
      else begin
        if r.failed = Bytes.empty then r.failed <- Bytes.make (r.memos * (n + 1)) no;
        let at = (memo * (n + 1)) + i in
        if Bytes.get r.failed at = yes then go r fail 0 else (push r lost at 0; go r choice i)
      end

(* ---- patterns ---------------------------------------------------------------------- *)

(* A text to look for. With [any_case] its letters are small and stand for the large ones, too; if k or s is among them, which have a third
   form, a text that is not [only_ascii] can match although it is not in there. *)
type plain = { text : string; at_start : bool; any_case : bool; only_ascii : bool }

type t = {
  pattern : string;
  options : string;
  plain : plain option;  (* lib/raw reads this and what is before it from C *)
  regex : Regex.t;
  once : bool;  (* whether there is only one place where it can begin *)
  steps : step array;
  first : int;
  leads : string;  (* with which bytes it can begin *)
  numbers : int;
  memos : int;
}

let rec once : Regex.node -> bool = function
  | At (Start | From) -> true
  | Seq (node :: _) | Group (_, node) | Atomic node -> once node
  | Alt nodes -> List.for_all once nodes
  | _ -> false

(* a letter of ASCII in any case, or what has none *)
let small (node : Regex.node) =
  match node with
  | Chars ((c, c') :: (d, d') :: others) when c = c' && c >= 65 && c <= 90 && d = d' && d = c + 32 && (others = [] || c = 75 || c = 83) -> String.make 1 (Char.chr d)
  | Text s when String.(equal (lowercase_ascii s) (uppercase_ascii s)) -> s
  | _ -> raise_notrace Not_found

(* a pattern without anything special is a text to look for *)
let plain_of (node : Regex.node) =
  let at_start, rest = match node with Seq (At Start :: rest) -> (true, rest) | Seq l -> (false, l) | node -> (false, [ node ]) in
  match rest with
  | [] -> Some { text = ""; at_start; any_case = false; only_ascii = false }
  | [ Text text ] -> Some { text; at_start; any_case = false; only_ascii = false }
  | nodes -> (
    match String.concat "" (List.map small nodes) with
    | text -> Some { text; at_start; any_case = true; only_ascii = String.(contains text 'k' || contains text 's') }
    | exception Not_found -> None)

(* the first [c] from [i] on and before [n] *)
let rec seek c s n i = if i < n && String.unsafe_get s i <> c then seek c s n (i + 1) else i

let rec found text s last i =
  let i = seek (String.unsafe_get text 0) s (last + 1) i in
  i <= last && (stands text (String.length text) 1 s i || found text s last (i + 1))

let has_text { text; at_start; any_case; _ } s =
  let s = if any_case then String.lowercase_ascii s else s and last = String.length s - String.length text in
  if text = "" then true else if at_start then last >= 0 && stands text (String.length text) 0 s 0 else found text s last 0

let compile ?(options = "") pattern =
  Pace.now ();
  String.iter (function 'i' | 'm' | 's' | 'x' | 'u' -> () | c -> Refused.refuse 51108 "invalid flag in regex options: %c" c) options;
  if String.contains pattern '\000' then Refused.refuse 51109 "Regular expression cannot contain a null byte";
  let regex = Regex.parse ~options pattern in
  let b = { regex; steps = [||]; firsts = [||]; count = 0; numbers = 3 * regex.groups; memos = 0 } in
  let matched = add b all Matched in
  let first = build b ~free:(not regex.refers) regex.node matched in
  { pattern; options; plain = plain_of regex.node; regex; once = once regex.node; steps = b.steps; first; leads = leads b.firsts.(first); numbers = b.numbers; memos = b.memos }

let properties = Letters.properties
let source t = (t.pattern, t.options)
let prefix t = match t.regex.node with Seq (At Start :: Text s :: rest) -> Some (s, rest = []) | _ -> None

let run t ~from text =
  let length = String.length text in
  { steps = t.steps; text; length; from; start = from; memos = t.memos; memory = (if t.numbers = 0 then [||] else Array.make (t.numbers + 30) (-1)); top = t.numbers;
    base = t.numbers; extra = 0; left = patience + (16 * length); rest = patience + (16 * length) - 5_000; failed = Bytes.empty }

(* where the first match ends, or -1 *)
let search t r =
  let rec from i =
    r.start <- i;
    match if i < r.length && not (allows t.leads r.text i) then -1 else go r t.first i with
    | -1 when i < r.length && not t.once -> from (skip t.leads r.text r.length (i + 1))
    | e -> e
  in
  from r.from

let is_ascii text = String.for_all (fun c -> c < '\128') text

let matches t text =
  let tried () = search t (run t ~from:0 text) >= 0 in
  match t.plain with Some plain -> has_text plain text || (plain.only_ascii && (not (is_ascii text)) && tried ()) | None -> tried ()

let exec t ~from text =
  let r = run t ~from text in
  match search t r with
  | -1 -> None
  | e -> Some (Array.init (t.regex.groups + 1) (fun g -> if g = 0 then (r.start, e) else (r.memory.(3 * (g - 1)), r.memory.((3 * (g - 1)) + 1))))
