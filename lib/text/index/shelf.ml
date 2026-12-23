type join = {
  of_ : int list;  (* the ids of the parts that are joined *)
  into : int;
  after : string;  (* the last word that is done, and nothing before the first *)
  at : int;  (* see {!Segment.writer} *)
  removed : int;  (* documents since it began: they may be in the new part *)
}

type t = {
  next : int;
  next_part : int;
  parts : Segment.t list;
  joins : join list;
  gone : int list;  (* the ids of parts that nobody asks any more, and that have pages yet *)
  languages : string list;
}

let parts t = t.parts
let next t = t.next
let languages t = t.languages

(* ---- in the table ------------------------------------------------------------------------------------------------- *)

let key = "a"

(* Of all records, and of how words are cut, folded and stemmed: an index with another number cannot be asked any more. *)
let format = 1

let save (table : Table.t) t =
  let bytes = Buffer.create 256 in
  let number = Varint.add bytes in
  let list f l =
    number (List.length l);
    List.iter f l
  in
  number format;
  number t.next;
  number t.next_part;
  list (fun (p : Segment.t) -> List.iter number [ p.id; p.first; p.next; p.documents; p.removed ]) t.parts;
  let join j =
    list number j.of_;
    List.iter number [ j.into; j.at; j.removed ];
    Varint.add_string bytes j.after
  in
  list join t.joins;
  list number t.gone;
  list (Varint.add_string bytes) t.languages;
  table.put key (Buffer.contents bytes)

(* Parts that follow each other, and joins of some of them: who goes on with anything else may not come to an end. *)
let is_right t =
  let follows from (p : Segment.t) =
    let is_right = p.id < t.next_part && p.first >= from && p.removed <= p.documents && p.documents <= p.next - p.first in
    if is_right then p.next else max_int
  in
  let is_part id = List.exists (fun (p : Segment.t) -> p.id = id) t.parts in
  List.fold_left follows 0 t.parts <= t.next && List.for_all (fun join -> join.of_ <> [] && List.for_all is_part join.of_) t.joins

let read (table : Table.t) =
  match table.find key with
  | None -> { next = 0; next_part = 0; parts = []; joins = []; gone = []; languages = [] }
  | Some text ->
      let reader = { Varint.text; at = 0 } in
      let number () = Varint.read reader in
      let list f = List.init (number ()) (fun _ -> f ()) in
      if number () <> format then Query.Refused.refuse 38 "another version of Burrow wrote this text index: drop it and create it again, or let validate repair it";
      let next = number () in
      let next_part = number () in
      let part () : Segment.t =
        let id = number () in
        let first = number () in
        let next = number () in
        let documents = number () in
        { id; first; next; documents; removed = number () }
      in
      let parts = list part in
      let join () =
        let of_ = list number in
        let into = number () in
        let at = number () in
        let removed = number () in
        { of_; into; at; removed; after = Varint.read_string reader }
      in
      let joins = list join in
      let gone = list number in
      let t = { next; next_part; parts; joins; gone; languages = list (fun () -> Varint.read_string reader) } in
      if is_right t then t else Varint.malformed ()

let part_of t number =
  match List.find_opt (fun (p : Segment.t) -> number < p.next) t.parts with Some p when number >= p.first -> p | _ -> Varint.malformed ()

(* ---- documents come and go -------------------------------------------------------------------------------------------- *)

let add table t draft ~without =
  let come (id, strings) = if without id then None else Some (id, strings) in
  let documents = List.map come (Draft.documents draft) in
  let there = List.length (List.filter Option.is_some documents) and count = List.length documents in
  if there = 0 then (t, 0)
  else begin
    let writer = Segment.writer table ~id:t.next_part ~at:0 in
    Draft.write draft writer;
    ignore (Segment.pause writer);
    Documents.add table ~first:t.next documents;
    let part = { Segment.id = t.next_part; first = t.next; next = t.next + count; documents = count; removed = count - there } in
    let names = List.map (fun (l : Language.t) -> l.name) (Draft.languages draft) in
    let languages = List.sort_uniq String.compare (names @ t.languages) in
    ({ t with next = part.next; next_part = t.next_part + 1; parts = t.parts @ [ part ]; languages }, Segment.written writer)
  end

let is_joined t (part : Segment.t) = List.exists (fun join -> List.mem part.id join.of_) t.joins

let remove table t id =
  match Documents.number table id with
  | None -> t
  | Some number ->
      Documents.remove table id number;
      let part = part_of t number in
      if part.removed >= part.documents then Varint.malformed ();
      let without = { part with removed = part.removed + 1 } in
      if without.removed = without.documents && not (is_joined t part) then
        { t with parts = List.filter (fun p -> p != part) t.parts; gone = part.id :: t.gone }
      else
        { t with
          parts = List.map (fun p -> if p == part then without else p) t.parts;
          joins = List.map (fun join -> if List.mem part.id join.of_ then { join with removed = join.removed + 1 } else join) t.joins }

(* ---- which parts are joined --------------------------------------------------------------------------------------------- *)

(* so many of about the same size: few where somebody searches in all of them, and more if they are only on their way into one *)
let few = 8
let many = 64

let size ~together (part : Segment.t) =
  let rec go n = if n < together then 0 else 1 + go (n / together) in
  go (part.documents - part.removed)

let too_many ~together t =
  let size = size ~together in
  let rec last_ones holds taken = function part :: rest when holds part -> last_ones holds (part :: taken) rest | _ -> taken in
  let free = last_ones (fun part -> not (is_joined t part)) [] (List.rev t.parts) in
  let enough most =
    let last = last_ones (fun part -> size part <= most) [] (List.rev free) in
    let of_this_size = List.length (List.filter (fun part -> size part = most) last) in
    if of_this_size >= together || List.length last >= together * together then Some last else None
  in
  List.find_map enough (List.sort_uniq Int.compare (List.map size free))

let half_empty t =
  Option.map (fun part -> [ part ]) (List.find_opt (fun (p : Segment.t) -> 2 * p.removed > p.documents && not (is_joined t p)) t.parts)

let begin_join t parts =
  let join = { of_ = List.map (fun (p : Segment.t) -> p.id) parts; into = t.next_part; after = ""; at = 0; removed = 0 } in
  { t with next_part = t.next_part + 1; joins = join :: t.joins }

(* ---- joining --------------------------------------------------------------------------------------------------------------- *)

(* whether the documents are there, asked in the order of their numbers *)
let presence table =
  let near = Documents.near table in
  fun number -> Documents.is_there (near number) number

let finish t join (parts : Segment.t list) =
  let sum f = List.fold_left (fun n part -> n + f part) 0 parts in
  let joined : Segment.t =
    { id = join.into;
      first = (List.hd parts).first;
      next = List.fold_left (fun _ (p : Segment.t) -> p.next) 0 parts;
      documents = sum (fun p -> p.documents - p.removed) + join.removed;
      removed = join.removed }
  in
  let place (p : Segment.t) = if p == List.hd parts then Some joined else if List.memq p parts then None else Some p in
  { t with parts = List.filter_map place t.parts; joins = List.filter (fun j -> j != join) t.joins; gone = join.of_ @ t.gone }

(* What has to be done yet of a part: how its lists are read, its next word and what follows. *)
type head = { place : int; lists : Segment.entry -> Postings.reader; entry : Segment.entry; rest : Segment.entry Seq.t }

let order a b = match String.compare a.entry.word b.entry.word with 0 -> Int.compare a.place b.place | order -> order

(* does a part of it, and says how much work is left *)
let go_on table t join ~work =
  let parts = List.filter (fun (p : Segment.t) -> List.mem p.id join.of_) t.parts in
  let base = (List.hd parts).first in
  let writer = Segment.writer table ~id:join.into ~at:join.at in
  let list = Postings.writer () in
  let all_there = List.for_all (fun (p : Segment.t) -> p.removed = 0) parts in
  let is_there = if all_there then Fun.const true else presence table in
  let copy reader =
    while Postings.document reader < max_int do
      if is_there (Postings.document reader) then Postings.add list (Postings.document reader) (Postings.places reader);
      Postings.next reader
    done
  in
  let start place part =
    match Segment.entries table part ~from:(join.after ^ "\000") () with
    | Seq.Nil -> None
    | Cons (entry, rest) -> Some { place; lists = Segment.postings table part; entry; rest }
  in
  let heads = Heap.make order (Array.of_list (List.filter_map Fun.id (List.mapi start parts))) in
  let rec each_word after work =
    match Heap.first heads with
    | None -> (None, work)
    | Some _ when work <= 0 -> (Some after, 0)
    | Some { entry = { word; _ }; _ } ->
        if String.compare word after <= 0 then Varint.malformed ();
        Postings.restart list ~base;
        let rec of_each_part () =
          match Heap.first heads with
          | Some ({ lists; entry; rest; _ } as head) when String.equal entry.word word ->
              copy (lists entry);
              (match rest () with Seq.Nil -> Heap.drop heads | Cons (entry, rest) -> Heap.replace heads { head with entry; rest });
              of_each_part ()
          | _ -> ()
        in
        of_each_part ();
        if Postings.documents list > 0 then Segment.add writer word list;
        each_word word (work - String.length word - Postings.length list)
  in
  let after, left = each_word join.after work in
  let at = Segment.pause writer in
  match after with
  | None -> (finish t join parts, left)
  | Some after -> ({ t with joins = List.map (fun j -> if j == join then { join with after; at } else j) t.joins }, left)

(* So many bytes are as quickly written as a page is removed. *)
let page = 1024

(* A part can have very many of them. *)
let rec clear table t ~work =
  match t.gone with
  | id :: others when work > 0 ->
      let most = (work / page) + 1 in
      let removed = Segment.remove table id ~most in
      clear table (if removed < most then { t with gone = others } else t) ~work:(work - (removed * page))
  | _ -> (t, work)

(* the one with the fewest documents first *)
let rec go_on_with_all table t ~together ~work =
  let t, work = clear table t ~work in
  match if work <= 0 then None else match too_many ~together t with None -> half_empty t | some -> some with
  | Some parts -> go_on_with_all table (begin_join t parts) ~together ~work
  | None ->
      let documents join =
        List.fold_left (fun n (p : Segment.t) -> if List.mem p.id join.of_ then n + p.documents else n) 0 t.parts
      in
      (match List.sort (fun a b -> Int.compare (documents a) (documents b)) t.joins with
       | join :: _ when work > 0 ->
           let t, left = go_on table t join ~work in
           go_on_with_all table t ~together ~work:left
       | _ -> t)

let settle = go_on_with_all ~together:few

(* Who writes meanwhile leaves small parts all the time, and they are joined as always. *)
let is_nearly_one t =
  let all = List.fold_left (fun n (part : Segment.t) -> n + part.documents) 0 t.parts in
  let most = List.fold_left (fun n (part : Segment.t) -> Int.max n (part.documents - part.removed)) 0 t.parts in
  8 * (all - most) <= all

let tidy table t ~all ~work =
  let is_done = t.gone = [] && if all then is_nearly_one t else t.joins = [] && too_many ~together:many t = None in
  if is_done then None else Some (go_on_with_all table (if all && t.joins = [] then begin_join t t.parts else t) ~together:many ~work)
