(* There are hundreds of thousands while a large collection gets its index, so they are small. *)
type word = {
  key : string;
  head : int;
  mutable string : int;
  mutable times : int;
  mutable before : (int * int) list;
  mutable list : Postings.writer;
}

let no_list = Postings.writer ()

let word key =
  let rec head n at = if at = 7 then n else head ((n lsl 8) lor if at < String.length key then Char.code key.[at] else 0) (at + 1) in
  { key; head = head 0 0; string = 0; times = 0; before = []; list = no_list }

let order a b = if a.head = b.head then String.compare a.key b.key else Int.compare a.head b.head
let left_out = word ""

(* ---- its documents ----------------------------------------------------------------------------------------------- *)

let add word document places =
  let is_first = word.list == no_list in
  if is_first then word.list <- Postings.writer ();
  Postings.add word.list document places;
  is_first

let take word =
  let list = word.list in
  word.list <- no_list;
  list

(* ---- in which string it is --------------------------------------------------------------------------------------- *)

let count word ~string ~first =
  if word.string = string then begin
    word.times <- word.times + 1;
    false
  end
  else begin
    let is_new = word.string < first in
    if not is_new then word.before <- (word.string - first, word.times) :: word.before else if word.before <> [] then word.before <- [];
    word.string <- string;
    word.times <- 1;
    is_new
  end

(* ---- from how it stands in a text to what it is ------------------------------------------------------------------- *)

(* An open hash table that is asked for a part of a text, without making a string of it. *)
type words = {
  mutable raw : string array;
  mutable starts : int array;  (* the first seven bytes of each, or fewer, as a number: most words are no longer *)
  mutable known : word array;
  mutable filled : int;
}

type t = { tables : (string, words) Hashtbl.t; (* by language *) by_key : (string, word) Hashtbl.t; mutable strings : int }
type table = { language : Language.t; words : words; all : t }

let clear words size =
  words.raw <- Array.make size "";
  words.starts <- Array.make size 0;
  words.known <- Array.make size left_out;
  words.filled <- 0

let table all (language : Language.t) =
  let words =
    match Hashtbl.find_opt all.tables language.name with
    | Some words -> words
    | None ->
        let words = { raw = [||]; starts = [||]; known = [||]; filled = 0 } in
        clear words 4096;
        Hashtbl.add all.tables language.name words;
        words
  in
  { language; words; all }

let start text first last =
  let length = Int.min 7 (last - first) in
  if first + 8 <= String.length text then Int64.to_int (String.get_int64_le text first) land ((1 lsl (8 * length)) - 1)
  else begin
    let n = ref 0 in
    for i = length - 1 downto 0 do n := (!n lsl 8) lor Char.code (String.unsafe_get text (first + i)) done;
    !n
  end

let rec hash text at last h = if at >= last then h lxor (h lsr 32) else hash text (at + 1) last ((h * 31) + Char.code (String.unsafe_get text at))

(* the bytes behind the seventh, from the last on *)
let rec same_rest text first raw at = at < 7 || (String.unsafe_get raw at = String.unsafe_get text (first + at) && same_rest text first raw (at - 1))

(* where it is, or where it belongs *)
let place words text first last start =
  let length = last - first and size = Array.length words.raw in
  let rec go at =
    let raw = Array.unsafe_get words.raw at in
    if String.length raw = 0 then at
    else if Array.unsafe_get words.starts at = start && String.length raw = length && same_rest text first raw (length - 1) then at
    else go ((at + 1) land (size - 1))
  in
  go (hash text (first + 7) last (start * 0x2545f4914f6cdd1d) land (size - 1))

let rec keep words raw word =
  if 2 * words.filled >= Array.length words.raw then begin
    let { raw = raws; known; _ } = words in
    clear words (2 * Array.length raws);
    Array.iteri (fun at raw -> if raw <> "" then keep words raw known.(at)) raws
  end;
  let length = String.length raw in
  let start = start raw 0 length in
  let at = place words raw 0 length start in
  words.raw.(at) <- raw;
  words.starts.(at) <- start;
  words.known.(at) <- word;
  words.filled <- words.filled + 1

(* Several raw words are the same one: Houses, houses. *)
let what_is all (language : Language.t) raw =
  match Language.known_by language raw with
  | None -> left_out
  | Some (stem, form) -> (
      let key = Term.key ~stem ~form in
      match Hashtbl.find_opt all.by_key key with
      | Some word -> word
      | None ->
          let word = word key in
          Hashtbl.add all.by_key key word;
          word)

let longest_kept = 64

let find { language; words; all } text first last =
  let at = place words text first last (start text first last) in
  if String.length (Array.unsafe_get words.raw at) > 0 then Array.unsafe_get words.known at
  else begin
    let raw = String.sub text first (last - first) in
    let word = what_is all language raw in
    if last - first <= longest_kept then keep words raw word;
    word
  end

let new_string all =
  all.strings <- all.strings + 1;
  all.strings

(* ---- for the next time ----------------------------------------------------------------------------------------------- *)

let make () = { tables = Hashtbl.create 1; by_key = Hashtbl.create 1024; strings = 0 }
let most_words = 300_000

(* A third of the words, those that were not met for the longest time. Every text has some that nobody meets again. *)
let forget all =
  let last = Array.of_seq (Seq.map (fun word -> word.string) (Hashtbl.to_seq_values all.by_key)) in
  Array.stable_sort Int.compare last;
  let since = last.(Array.length last / 3) in
  let is_kept word = word == left_out || word.string > since in
  let keep_some words =
    let { raw; known; _ } = words in
    clear words 4096;
    Array.iteri (fun at raw -> if raw <> "" && is_kept known.(at) then keep words raw known.(at)) raw
  in
  Hashtbl.filter_map_inplace (fun _ word -> if is_kept word then Some word else None) all.by_key;
  Hashtbl.iter (fun _ words -> keep_some words) all.tables

(* The one that was used last. Whoever takes it leaves nothing there. *)
let idle : t Weak.t Atomic.t = Atomic.make (Weak.create 1)

let use f =
  let all =
    match Weak.get (Atomic.exchange idle (Weak.create 1)) 0 with
    | Some all -> if Hashtbl.length all.by_key > most_words then forget all; all
    | None -> make ()
  in
  let result = f all in
  let left = Weak.create 1 in
  Weak.set left 0 (Some all);
  Atomic.set idle left;
  result
