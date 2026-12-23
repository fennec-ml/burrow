type word = { key : string; stem : string; mutable last_string : int; mutable times : int; mutable places : Postings.places }
type t = { strings : Score.string_ list; words : (word * Postings.places) list; odd : bool }

(* ---- the words met before ------------------------------------------------------------------------------------ *)

(* An open hash table from how a word stands in the text to what it is: it is looked up there, without making a string of it. *)
type table = { mutable raw : string array; mutable known : word array; mutable filled : int }

let word ~key ~stem = { key; stem; last_string = 0; times = 0; places = [] }
let left_out = word ~key:"" ~stem:""
let table size = { raw = Array.make size ""; known = Array.make size left_out; filled = 0 }

let hash text first last =
  let h = ref 0 in
  for at = first to last - 1 do h := (!h * 31) + Char.code (String.unsafe_get text at) done;
  !h lxor (!h lsr 15)

let is_at text first last raw =
  let rec same i = i < 0 || (String.unsafe_get raw i = String.unsafe_get text (first + i) && same (i - 1)) in
  String.length raw = last - first && same (last - first - 1)

(* where it is, or where it belongs *)
let place table text first last =
  let last_place = Array.length table.raw - 1 in
  let rec go at =
    let raw = Array.unsafe_get table.raw at in
    if String.length raw = 0 || is_at text first last raw then at else go ((at + 1) land last_place)
  in
  go (hash text first last land last_place)

let rec add table raw word =
  if 2 * table.filled >= Array.length table.raw then begin
    let { raw = raws; known; _ } = table in
    let size = 2 * Array.length raws in
    table.raw <- Array.make size "";
    table.known <- Array.make size left_out;
    table.filled <- 0;
    Array.iteri (fun i raw -> if raw <> "" then add table raw known.(i)) raws
  end;
  let at = place table raw 0 (String.length raw) in
  table.raw.(at) <- raw;
  table.known.(at) <- word;
  table.filled <- table.filled + 1

type cache = { tables : (string, table) Hashtbl.t; (* by language *) by_key : (string, word) Hashtbl.t; mutable strings : int }

let cache () = { tables = Hashtbl.create 1; by_key = Hashtbl.create 1024; strings = 0 }
let idle : cache list Atomic.t = Atomic.make []
let most_words = 100_000

let rec take () =
  match Atomic.get idle with [] -> cache () | (first :: rest) as all -> if Atomic.compare_and_set idle all rest then first else take ()

let rec give_back cache =
  let all = Atomic.get idle in
  if not (Atomic.compare_and_set idle all (cache :: all)) then give_back cache

let with_cache f =
  let cache = take () in
  let result = f cache in
  if Hashtbl.length cache.by_key < most_words then give_back cache;
  result

let table_of cache (language : Language.t) =
  match Hashtbl.find_opt cache.tables language.name with
  | Some table -> table
  | None ->
      let table = table 4096 in
      Hashtbl.add cache.tables language.name table;
      table

(* ---- one word --------------------------------------------------------------------------------------------------- *)

let shared cache ~key ~stem =
  match Hashtbl.find_opt cache.by_key key with
  | Some word -> word
  | None ->
      let word = word ~key ~stem in
      Hashtbl.add cache.by_key key word;
      word

(* U+FEFF, of which nothing is left in a word but in a phrase *)
let has_byte_order_mark raw = String.contains raw '\xef' && Letters.fold ~case:true ~diacritics:true raw <> Language.whole raw

let of_raw cache table (language : Language.t) raw =
  let form = Letters.fold ~turkish:language.turkish (Language.whole raw) in
  let odd = String.length form > Term.longest || has_byte_order_mark raw in
  let word =
    if Language.leaves_out language raw then left_out
    else
      let stem = Language.stem language raw in
      shared cache ~key:(Term.key ~stem ~form) ~stem
  in
  if not odd then add table raw word;
  (word, odd)

let find cache table language text first last =
  let at = place table text first last in
  if table.raw.(at) <> "" then (table.known.(at), false) else of_raw cache table language (String.sub text first (last - first))

(* ---- the strings of a document ------------------------------------------------------------------------------------- *)

(* whether nothing is left in a phrase of what is between two words *)
let vanishes text first last = first < last && String.contains "^`\xe2" text.[first] && Letters.fold (String.sub text first (last - first)) = ""

(* the words of one string with how often they are there, how many these are, and whether the string is odd *)
let count cache (language : Language.t) text =
  let table = table_of cache language in
  cache.strings <- cache.strings + 1;
  let this = cache.strings in
  let length = ref 0 and words = ref [] and odd = ref false and behind = ref max_int in
  let word first last =
    if vanishes text !behind first then odd := true;
    behind := last;
    let word, unlike = find cache table language text first last in
    if unlike then odd := true;
    if word != left_out then begin
      incr length;
      if word.last_string = this then word.times <- word.times + 1
      else begin
        word.last_string <- this;
        word.times <- 1;
        words := word :: !words
      end
    end
  in
  Words.iter ~apostrophe:language.apostrophe text word;
  (!words, !length, !odd)

let is_whole text = function [ { stem; times = 1; _ } ] -> String.equal (String.lowercase_ascii (Words.text_of text)) stem | _ -> false

let of_document cache fields doc =
  let strings = ref [] and place = ref 0 and all = ref [] and odd = ref false in
  let string text ~weight language =
    let words, length, unlike = count cache language text in
    if unlike then odd := true;
    if length > 0 then begin
      strings := { Score.weight; length; whole = is_whole text words } :: !strings;
      let add word =
        if word.places = [] then all := word :: !all;
        word.places <- (!place, word.times) :: word.places
      in
      List.iter add words;
      incr place
    end
  in
  Fields.iter fields doc string;
  let placed word =
    let places = List.rev word.places in
    word.places <- [];
    (word, places)
  in
  { strings = List.rev !strings; words = List.map placed !all; odd = !odd }
