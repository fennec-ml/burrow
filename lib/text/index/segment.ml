type t = { id : int; first : int; next : int; documents : int; removed : int }
type entry = { word : string; documents : int; at : int; length : int }

let words_of id = "w" ^ Table.number id
let lists_of id = "l" ^ Table.number id

(* So that two pages of words fill one of LMDB's, and one of lists several of them, whatever size these have. *)
let page_of_words = 1900 - Pairs.size
let page_of_lists = 16_368

(* ---- reading ------------------------------------------------------------------------------------------------------- *)

(* A page of words has its last word as the key: the first page from a word on is where that is, if it is anywhere. *)
let pages (table : Table.t) t ~from =
  let prefix = words_of t.id in
  let page (key, text) =
    let before = String.length prefix in
    if not (String.starts_with ~prefix key) then None
    else if String.length text < Pairs.size then Varint.malformed ()
    else Some (String.sub key before (String.length key - before), text)
  in
  let rec go pages () = match pages () with Seq.Nil -> Seq.Nil | Cons (it, rest) -> ( match page it with None -> Nil | Some page -> Cons (page, go rest)) in
  go (table.from (prefix ^ from))

type place = {
  reader : Varint.reader;
  mutable word : Bytes.t;
  mutable length : int;
  mutable documents : int;
  mutable at : int;
  mutable bytes : int;  (* of its list *)
}

let before_first page =
  let reader = { Varint.text = page; at = Pairs.size } in
  { reader; word = Bytes.create 64; length = 0; documents = 0; at = Varint.read reader; bytes = 0 }

let next ({ reader; _ } as place) =
  reader.at < String.length reader.text
  && begin
    let shared = Varint.read reader in
    let own = Varint.read reader in
    if shared > place.length || own > String.length reader.text - reader.at then Varint.malformed ();
    if shared + own > Bytes.length place.word then place.word <- Bytes.extend place.word 0 (shared + own);
    for at = 0 to own - 1 do Bytes.unsafe_set place.word (shared + at) (String.unsafe_get reader.text (reader.at + at)) done;
    reader.at <- reader.at + own;
    place.length <- shared + own;
    place.at <- place.at + place.bytes;
    place.documents <- Varint.read reader;
    place.bytes <- Varint.read reader;
    true
  end

let entry { word; length; documents; at; bytes; _ } = { word = Bytes.sub_string word 0 length; documents; at; length = bytes }

let is_before { word; length; _ } text =
  let rec go at =
    at < String.length text
    && (at = length
       ||
       let a = Bytes.unsafe_get word at and b = String.unsafe_get text at in
       a < b || (a = b && go (at + 1)))
  in
  go 0

let entries table t ~from =
  let of_page (_, page) =
    let place = before_first page in
    let rec all () = if next place then Seq.Cons (entry place, all) else Seq.Nil in
    let rec behind () = if not (next place) then Seq.Nil else if is_before place from then behind () else Seq.Cons (entry place, all) in
    behind
  in
  Seq.concat_map of_page (pages table t ~from)

let starting table t prefix =
  List.of_seq (Seq.take_while (fun (entry : entry) -> String.starts_with ~prefix entry.word) (entries table t ~from:prefix))

let list_page (table : Table.t) id number =
  match table.find (lists_of id ^ Table.number number) with Some page -> page | None -> Varint.malformed ()

(* The lists of words that follow each other mostly lie in one page. *)
let postings table (t : t) =
  let last = ref (-1, "") in
  let page number =
    if fst !last <> number then last := (number, list_page table t.id number);
    snd !last
  in
  fun ({ at; length; _ } : entry) ->
    let number = ref (at / page_of_lists) in
    let more () =
      incr number;
      page !number
    in
    Postings.reader ~base:t.first ~upto:t.next ~length ~at:(at mod page_of_lists) (page !number) more

(* ---- writing --------------------------------------------------------------------------------------------------------- *)

type writer = {
  table : Table.t;
  id : int;
  words : Buffer.t;
  pairs : Pairs.set;  (* of the words that are in there *)
  mutable last : string;  (* the word that was written last *)
  lists : Buffer.t;  (* the page that is being filled *)
  mutable at : int;
  mutable written : int;
}

let writer table ~id ~at =
  let lists = Buffer.create page_of_lists in
  if at mod page_of_lists > 0 then Buffer.add_string lists (list_page table id (at / page_of_lists));
  { table; id; words = Buffer.create page_of_words; pairs = Pairs.empty (); last = ""; lists; at; written = 0 }

let put_words w =
  if Buffer.length w.words > 0 then w.table.put (words_of w.id ^ w.last) (Pairs.to_string w.pairs ^ Buffer.contents w.words);
  Buffer.clear w.words;
  Pairs.clear w.pairs;
  w.last <- ""

let put_list w = w.table.put (lists_of w.id ^ Table.number ((w.at - 1) / page_of_lists)) (Buffer.contents w.lists)

let rec add_list w list from =
  let length = Int.min (Postings.length list - from) (page_of_lists - Buffer.length w.lists) in
  Buffer.add_subbytes w.lists (Postings.bytes list) from length;
  w.at <- w.at + length;
  if Buffer.length w.lists = page_of_lists then begin
    put_list w;
    Buffer.clear w.lists
  end;
  if from + length < Postings.length list then add_list w list (from + length)

let rec shared a b n =
  if n < String.length a && n < String.length b && String.unsafe_get a n = String.unsafe_get b n then shared a b (n + 1) else n

let add w word list =
  if Buffer.length w.words + String.length word > page_of_words then put_words w;
  if Buffer.length w.words = 0 then Varint.add w.words w.at;
  let shared = shared w.last word 0 in
  Varint.add w.words shared;
  Varint.add_string w.words (String.sub word shared (String.length word - shared));
  Pairs.add w.pairs word ~from:shared;
  Varint.add w.words (Postings.documents list);
  Varint.add w.words (Postings.length list);
  w.last <- word;
  w.written <- w.written + String.length word + Postings.length list;
  add_list w list 0

let written w = w.written

let pause w =
  put_words w;
  if Buffer.length w.lists > 0 then put_list w;
  w.at

let remove table id ~most =
  let words = Table.remove_some table (words_of id) ~most in
  words + Table.remove_some table (lists_of id) ~most:(most - words)
