type t = { id : int; first : int; next : int; documents : int; removed : int }
type entry = { word : string; documents : int; at : int; length : int }

let words_of id = "w" ^ Table.number id
let lists_of id = "l" ^ Table.number id

(* So that two pages of words fill one of LMDB's, and one of lists several of them, whatever size these have. *)
let page_of_words = 1900
let page_of_lists = 16_368

(* ---- reading ------------------------------------------------------------------------------------------------------- *)

(* A page of words has its last word as the key: the first page from a word on is where that is, if it is anywhere. *)
let page text ~from =
  let reader = { Varint.text; at = 0 } in
  let rec go word at () =
    if reader.at = String.length text then Seq.Nil
    else begin
      let shared = Varint.read reader in
      let own = Varint.read_string reader in
      let documents = Varint.read reader in
      let length = Varint.read reader in
      let word = if shared = 0 then own else String.sub word 0 shared ^ own in
      let next = go word (at + length) in
      if String.compare word from < 0 then next () else Seq.Cons ({ word; documents; at; length }, next)
    end
  in
  fun () -> go "" (Varint.read reader) ()

let entries (table : Table.t) t ~from =
  let prefix = words_of t.id in
  let pages = Seq.take_while (fun (key, _) -> String.starts_with ~prefix key) (table.from (prefix ^ from)) in
  Seq.concat_map (fun (_, text) -> page text ~from) pages

let starting table t prefix =
  List.of_seq (Seq.take_while (fun entry -> String.starts_with ~prefix entry.word) (entries table t ~from:prefix))

let list_page (table : Table.t) id number =
  match table.find (lists_of id ^ Table.number number) with Some page -> page | None -> Varint.malformed ()

(* The lists of words that follow each other mostly lie in one page. *)
let postings table (t : t) =
  let last = ref (-1, "") in
  let page number =
    if fst !last <> number then last := (number, list_page table t.id number);
    snd !last
  in
  fun entry ->
    let number = ref (entry.at / page_of_lists) in
    let more () =
      incr number;
      page !number
    in
    Postings.reader ~base:t.first ~length:entry.length ~at:(entry.at mod page_of_lists) (page !number) more

(* ---- writing --------------------------------------------------------------------------------------------------------- *)

type writer = {
  table : Table.t;
  id : int;
  words : Buffer.t;
  mutable last : string;  (* the word that was written last *)
  lists : Buffer.t;  (* the page that is being filled *)
  mutable at : int;
  mutable written : int;
}

let writer table ~id ~at =
  let lists = Buffer.create page_of_lists in
  if at mod page_of_lists > 0 then Buffer.add_string lists (list_page table id (at / page_of_lists));
  { table; id; words = Buffer.create page_of_words; last = ""; lists; at; written = 0 }

let put_words w =
  if Buffer.length w.words > 0 then w.table.put (words_of w.id ^ w.last) (Buffer.contents w.words);
  Buffer.clear w.words;
  w.last <- ""

let put_list w = w.table.put (lists_of w.id ^ Table.number ((w.at - 1) / page_of_lists)) (Buffer.contents w.lists)

let rec add_list w bytes from =
  let length = Int.min (Buffer.length bytes - from) (page_of_lists - Buffer.length w.lists) in
  Buffer.add_string w.lists (Buffer.sub bytes from length);
  w.at <- w.at + length;
  if Buffer.length w.lists = page_of_lists then begin
    put_list w;
    Buffer.clear w.lists
  end;
  if from + length < Buffer.length bytes then add_list w bytes (from + length)

let rec shared a b n =
  if n < String.length a && n < String.length b && String.unsafe_get a n = String.unsafe_get b n then shared a b (n + 1) else n

let add w word postings =
  let bytes = Postings.bytes postings in
  if Buffer.length w.words + String.length word > page_of_words then put_words w;
  if Buffer.length w.words = 0 then Varint.add w.words w.at;
  let shared = shared w.last word 0 in
  Varint.add w.words shared;
  Varint.add_string w.words (String.sub word shared (String.length word - shared));
  Varint.add w.words (Postings.documents postings);
  Varint.add w.words (Buffer.length bytes);
  w.last <- word;
  w.written <- w.written + String.length word + Buffer.length bytes;
  add_list w bytes 0

let written w = w.written

let pause w =
  put_words w;
  if Buffer.length w.lists > 0 then put_list w;
  w.at

let remove table (t : t) =
  Table.clear table (words_of t.id);
  Table.clear table (lists_of t.id)
