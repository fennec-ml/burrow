type join = {
  of_ : int list;  (* the ids of the parts that are joined *)
  into : int;
  after : string;  (* the last word that is done, and nothing before the first *)
  at : int;  (* see {!Segment.writer} *)
  removed : int;  (* documents since it began: they may be in the new part *)
}

type t = { next : int; next_part : int; parts : Segment.t list; joins : join list; languages : string list }

let parts t = t.parts
let next t = t.next
let languages t = t.languages

(* ---- in the table ------------------------------------------------------------------------------------------------- *)

let key = "a"

let save (table : Table.t) t =
  let bytes = Buffer.create 256 in
  let number = Varint.add bytes in
  let list f l =
    number (List.length l);
    List.iter f l
  in
  number t.next;
  number t.next_part;
  list (fun (p : Segment.t) -> List.iter number [ p.id; p.first; p.next; p.documents; p.removed ]) t.parts;
  let join j =
    list number j.of_;
    List.iter number [ j.into; j.at; j.removed ];
    Varint.add_string bytes j.after
  in
  list join t.joins;
  list (Varint.add_string bytes) t.languages;
  table.put key (Buffer.contents bytes)

let read (table : Table.t) =
  match table.find key with
  | None -> { next = 0; next_part = 0; parts = []; joins = []; languages = [] }
  | Some text ->
      let reader = { Varint.text; at = 0 } in
      let number () = Varint.read reader in
      let list f = List.init (number ()) (fun _ -> f ()) in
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
      { next; next_part; parts; joins; languages = list (fun () -> Varint.read_string reader) }

(* ---- documents come and go -------------------------------------------------------------------------------------------- *)

let add table t write =
  let writer = Segment.writer table ~id:t.next_part ~at:0 in
  let documents, languages = write writer ~first:t.next in
  ignore (Segment.pause writer);
  if documents = [] then t
  else begin
    Documents.add table ~first:t.next documents;
    let count = List.length documents in
    let part = { Segment.id = t.next_part; first = t.next; next = t.next + count; documents = count; removed = 0 } in
    let names = List.map (fun (l : Language.t) -> l.name) languages in
    { t with
      next = part.next;
      next_part = t.next_part + 1;
      parts = t.parts @ [ part ];
      languages = List.sort_uniq String.compare (names @ t.languages) }
  end

let is_joined t (part : Segment.t) = List.exists (fun join -> List.mem part.id join.of_) t.joins

let remove table t id =
  match Documents.number table id with
  | None -> t
  | Some number ->
      Documents.remove table id number;
      let part = List.find (fun (p : Segment.t) -> number < p.next) t.parts in
      let without = { part with removed = part.removed + 1 } in
      if without.removed = without.documents && not (is_joined t part) then begin
        Segment.remove table part;
        { t with parts = List.filter (fun p -> p != part) t.parts }
      end
      else
        { t with
          parts = List.map (fun p -> if p == part then without else p) t.parts;
          joins = List.map (fun join -> if List.mem part.id join.of_ then { join with removed = join.removed + 1 } else join) t.joins }

(* ---- which parts are joined --------------------------------------------------------------------------------------------- *)

let together = 8

let size (part : Segment.t) =
  let rec go n = if n < together then 0 else 1 + go (n / together) in
  go (part.documents - part.removed)

(* the last ones up to this size *)
let last_up_to most parts =
  let rec go taken = function part :: rest when size part <= most -> go (part :: taken) rest | _ -> taken in
  go [] (List.rev parts)

let too_many t =
  let free = List.rev (List.of_seq (Seq.take_while (fun part -> not (is_joined t part)) (List.to_seq (List.rev t.parts)))) in
  let enough most =
    let last = last_up_to most free in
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
  let record = ref (Documents.around table 0) in
  fun number ->
    if number / Documents.at_once <> Documents.first !record / Documents.at_once then record := Documents.around table number;
    Documents.is_there !record number

let finish table t join (parts : Segment.t list) =
  let sum f = List.fold_left (fun n part -> n + f part) 0 parts in
  let joined : Segment.t =
    { id = join.into;
      first = (List.hd parts).first;
      next = List.fold_left (fun _ (p : Segment.t) -> p.next) 0 parts;
      documents = sum (fun p -> p.documents - p.removed) + join.removed;
      removed = join.removed }
  in
  List.iter (Segment.remove table) parts;
  let place (p : Segment.t) = if p == List.hd parts then Some joined else if List.memq p parts then None else Some p in
  { t with parts = List.filter_map place t.parts; joins = List.filter (fun j -> j != join) t.joins }

(* does a part of it, and says how much work is left *)
let go_on table t join ~work =
  let parts = List.filter (fun (p : Segment.t) -> List.mem p.id join.of_) t.parts in
  let base = (List.hd parts).first in
  let writer = Segment.writer table ~id:join.into ~at:join.at in
  let postings = Postings.writer () in
  let all_there = List.for_all (fun (p : Segment.t) -> p.removed = 0) parts in
  let is_there = if all_there then Fun.const true else presence table in
  let copy word (part, (entry : Segment.entry), rest) =
    if entry.word <> word then (part, entry, rest) :: []
    else begin
      let reader = Segment.postings table part entry in
      while Postings.document reader < max_int do
        if is_there (Postings.document reader) then Postings.add postings (Postings.document reader) (Postings.places reader);
        Postings.next reader
      done;
      match rest () with Seq.Nil -> [] | Cons (entry, rest) -> [ (part, entry, rest) ]
    end
  in
  let rec each_word heads after work =
    match heads with
    | [] -> (None, work)
    | _ when work <= 0 -> (Some after, 0)
    | (_, (first : Segment.entry), _) :: others ->
        let word = List.fold_left (fun least (_, (e : Segment.entry), _) -> if String.compare e.word least < 0 then e.word else least) first.word others in
        Postings.restart postings ~base;
        let heads = List.concat_map (copy word) heads in
        if Postings.documents postings > 0 then Segment.add writer word postings;
        each_word heads word (work - String.length word - Buffer.length (Postings.bytes postings))
  in
  let head part = match Segment.entries table part ~from:(join.after ^ "\000") () with Seq.Nil -> None | Cons (entry, rest) -> Some (part, entry, rest) in
  let after, left = each_word (List.filter_map head parts) join.after work in
  let at = Segment.pause writer in
  match after with
  | None -> (finish table t join parts, left)
  | Some after -> ({ t with joins = List.map (fun j -> if j == join then { join with after; at } else j) t.joins }, left)

(* the one with the fewest documents first *)
let rec settle table t ~work =
  match if work <= 0 then None else match too_many t with None -> half_empty t | some -> some with
  | Some parts -> settle table (begin_join t parts) ~work
  | None ->
      let documents join =
        List.fold_left (fun n (p : Segment.t) -> if List.mem p.id join.of_ then n + p.documents else n) 0 t.parts
      in
      (match List.sort (fun a b -> Int.compare (documents a) (documents b)) t.joins with
       | join :: _ when work > 0 ->
           let t, left = go_on table t join ~work in
           settle table t ~work:left
       | _ -> t)

let one_part table t ~work =
  match (t.parts, t.joins) with
  | ([] | [ { removed = 0; _ } ]), [] -> None
  | parts, [] -> Some (settle table (begin_join t parts) ~work)
  | _ -> Some (settle table t ~work)
