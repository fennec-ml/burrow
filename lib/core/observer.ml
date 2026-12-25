open Query

type query = {
  selector : Matcher.t;
  order : Sorter.t;
  far : (Bson.t -> float) option;
  skip : int;
  limit : int;
  projection : Projection.t;
  collation : Collation.t option;
  scored : bool;
  beside : string list;
  tell : (Bson.t -> Bson.t) option;
}

(* MongoDB looks at the projection before the sort, which shows in what it refuses, and does not sort what it looks up by its
   [_id] alone, even if that could not be sorted. *)
(* It is asked of the same document by the selector, the order and the projection. *)
let remembering score =
  let last = ref (Bson.Null, None) in
  fun doc ->
    let same, known = !last in
    if same == doc then known
    else begin
      let found = score doc in
      last := (doc, found);
      found
    end

let plain ?vars ?collation ?text ?(unique = Fun.const true) (q : Backend.query) =
  let vars = match vars with Some vars -> vars | None -> Vars.(scripted none) in
  let vars = Vars.within collation (Vars.collated q.collation vars) in
  let selector = Matcher.plain ~vars q.selector in
  let asked = Matcher.text selector in
  let can_be_scored = Matcher.has_text selector in
  let near = Matcher.near selector in
  (* most often nothing does, and then none of this is done *)
  let asks = Scored.asks q.fields || Scored.asks q.sort in
  let known = if asks then Scored.of_find vars.meta ~is_near:(Option.is_some near) ~sort:q.sort q.fields else [] in
  let vars = if asks then { vars with meta = (if can_be_scored then Scored.text @ known else known) } else vars in
  let projection = Projection.plain ~vars q.fields in
  if Projection.positional projection then Matcher.check_positional selector;
  let order = Sorter.of_find ~vars q.sort in
  if Sorter.natural order && (can_be_scored || Option.is_some near) then
    Refused.refuse 2 "%s expression not allowed with $natural sort order" (if can_be_scored then "text" else "geoNear");
  let is_one () = Option.is_some (Matcher.id ?collation selector) && unique () in
  let is_sorted = not (List.is_empty (Sorter.paths order)) in
  let order = if is_sorted && (not (asks && Scored.is_beside known)) && is_one () then Sorter.none else order in
  let scored = asks && Option.is_some asked && (Scored.is_asked q.fields || Scored.is_asked q.sort) in
  let selector, tell =
    match (asked, text, near) with
    | Some { asked; _ }, Some search, _ ->
      let score = remembering (search asked).Text_index.score in
      (Matcher.with_text selector (Selector.whole (fun doc -> Option.is_some (score doc))), if scored then Some (Scored.told_score score) else None)
    | _, _, Some near when asks -> (selector, Scored.told_by known ~nearest:Vocabulary.nearest near.centre near.field)
    | _ -> (selector, None)
  in
  let far = if List.is_empty (Sorter.fields order) then Option.map Matcher.distance near else None in
  let beside = if asks then Scored.are_there known else [] in
  { selector; projection; order; far; skip = q.skip; limit = q.limit; collation = vars.collation; scored; beside; tell }

let query ?vars ?collation ?text ?unique q = Vocabulary.whole (); plain ?vars ?collation ?text ?unique q

let said collation (q : Backend.query) =
  match q.collation with None | Some (Document []) -> { q with collation = Option.map Collation.to_bson collation } | Some _ -> q

let matching ?(limit = 0) selector =
  { selector; order = Sorter.none; skip = 0; limit; projection = Projection.none; far = None; collation = None; scored = false; beside = []; tell = None }

let wanted q = if q.limit = 0 then max_int else Num.sum q.skip q.limit

let told q doc = Scored.told q.tell doc

let looks_beside q = q.scored || not (List.is_empty q.beside)

let shown q tell =
  let position = if Projection.positional q.projection then Matcher.position q.selector else Fun.const None in
  let show doc = Projection.apply ?position:(position doc) q.projection doc in
  if looks_beside q then fun doc -> Scored.bare (show (Scored.told tell doc)) else if q.projection == Projection.none then Fun.id else show

let project q = shown q q.tell

let project_changed ~after q =
  if after && Projection.positional q.projection then Refused.refuse 2 "cannot use a positional projection and return the new document";
  shown q None

(* ---- moves -------------------------------------------------------------------------------------------- *)

type move =
  | Added of { id : string; doc : Bson.t; fields : Bson.t }
  | Changed of { id : string; was : Bson.t; now : Bson.t; set : Bson.t; cleared : string list }
  | Removed of { id : string; was : Bson.t }

let by_fields ~added ~changed ~removed = function
  | Added { id; fields; _ } -> added id fields
  | Changed { id; set; cleared; _ } -> changed id set cleared
  | Removed { id; _ } -> removed id

let by_document ~added ~changed ~removed = function
  | Added { doc; _ } -> added doc
  | Changed { was; now; _ } -> changed now was
  | Removed { was; _ } -> removed was

type counter = { asked : Backend.query; begin_with : int -> unit; move : move -> unit; settled : unit -> unit }

let counter ?collation selector tell =
  let there = ref 0 and told = ref (-1) in
  {
    asked = Backend.query ~selector ~fields:(Document [ ("_id", Int 1) ]) ?collation ();
    begin_with = ( := ) there;
    move = (function Added _ -> incr there | Removed _ -> decr there | Changed _ -> ());
    settled = (fun () -> if !there <> !told then begin told := !there; tell !there end);
  }

let come id doc = Added { id = Diff.id_to_string id; doc; fields = Diff.fields_without_id doc }
let gone id was = Removed { id = Diff.id_to_string id; was }

let move id was now =
  match (was, now) with
  | None, None -> []
  | None, Some doc -> [ come id doc ]
  | Some was, None -> [ gone id was ]
  | Some was, Some now -> (
    match Diff.diff_fields ~old_doc:was ~new_doc:now with
    | [], [] -> []
    | set, cleared -> [ Changed { id = Diff.id_to_string id; was; now; set = Document set; cleared } ])

(* ---- what is shown ------------------------------------------------------------------------------------- *)

module Ids = Map.Make (Bson)

type row = { id : Bson.t; doc : Bson.t; key : Bson.t list; place : int }

type shown =
  | Not_kept
  | All of row Ids.t
  | First of { first : row array; more : bool } (* of a window, in order. There are [more] behind them *)

let nowhere = -1
let key q doc = match q.far with Some far -> [ Bson.Float (far doc) ] | None -> Sorter.key q.order (told q doc)

let row q =
  let project = project q in
  fun (place, doc) -> { id = Option.value ~default:Bson.Null (Bson.get doc "_id"); doc = project doc; key = key q doc; place }

let added r = come r.id r.doc

(* none for documents of which only the collection knows which comes first *)
let compare_rows q a b =
  match if Option.is_some q.far then List.compare Bson.compare a.key b.key else Sorter.compare_keys q.order a.key b.key with
  | 0 when a.place = nowhere || b.place = nowhere -> 0
  | 0 -> if Sorter.backwards q.order then Int.compare b.place a.place else Int.compare a.place b.place
  | c -> c

let is_window q = q.skip > 0 || q.limit > 0

(* A window keeps as many behind it as it shows: that many can leave it before anything is read again. *)
let reserve limit = max 10 limit
let most q = Num.sum (wanted q) (reserve q.limit)

(* A row has the document as it is shown, and the values by which it is sorted. *)
let of_a_row q : Bson.t =
  match Projection.paths q.projection with
  | Some shown when not (looks_beside q || Projection.positional q.projection) ->
    let near = Option.map (fun (near : Matcher.near) -> near.field) (Matcher.near q.selector) in
    let read = ("_id" :: Option.to_list near) @ List.map fst (Sorter.fields q.order) @ shown in
    Document (List.map (fun name -> (name, Bson.Int 1)) (Path.tops read))
  | _ -> Document []

let wide q (asked : Backend.query) =
  { asked with skip = 0; limit = (if q.limit = 0 then 0 else most q); fields = of_a_row q }

let show q ~remember rows =
  if is_window q then
    let first = Array.of_list rows in
    First { first; more = Array.length first >= most q }
  else if remember then All (List.fold_left (fun all r -> Ids.add r.id r all) Ids.empty rows)
  else Not_kept

let window q first =
  let from = min q.skip (Array.length first) in
  Array.to_list (Array.sub first from (min (wanted q) (Array.length first) - from))

let rows q = function
  | Not_kept -> []
  | First { first; _ } -> window q first
  | All shown -> List.stable_sort (compare_rows q) (List.map snd (Ids.bindings shown))

let place_of first id =
  let rec go i = if i = Array.length first then -1 else if Bson.equal first.(i).id id then i else go (i + 1) in
  go 0

let holds shown id = match shown with Not_kept -> false | All shown -> Ids.mem id shown | First { first; _ } -> place_of first id >= 0
let held = function Not_kept -> [] | All shown -> List.map fst (Ids.bindings shown) | First { first; _ } -> List.map (fun r -> r.id) (Array.to_list first)

let moves q ~was ~now =
  let table shown = List.fold_left (fun all r -> Ids.add r.id r all) Ids.empty (rows q shown) in
  let old = table was and current = table now in
  let left = List.filter (fun r -> not (Ids.mem r.id current)) (rows q was) in
  List.map (fun r -> gone r.id r.doc) left
  @ List.concat_map (fun r -> move r.id (Option.map (fun old -> old.doc) (Ids.find_opt r.id old)) (Some r.doc)) (rows q now)

(* ---- changes -------------------------------------------------------------------------------------------- *)

type change = { shown : shown; moves : move list; let_go : Bson.t list }

exception Read_again

let without i rows = Array.append (Array.sub rows 0 i) (Array.sub rows (i + 1) (Array.length rows - i - 1))
let with_ row i rows = Array.concat [ Array.sub rows 0 i; [| row |]; Array.sub rows i (Array.length rows - i) ]

let find_place q row rows =
  let rec go lo hi =
    if lo = hi then lo
    else
      let mid = (lo + hi) / 2 in
      match compare_rows q row rows.(mid) with 0 -> raise Read_again | c -> if c < 0 then go lo mid else go (mid + 1) hi
  in
  go 0 (Array.length rows)

let in_window q i = i >= q.skip && i < wanted q

(* A document has left the place [out] and come to the place [into], where -1 is none. Besides itself only those at the edges of
   the window can have crossed them, and by one place. *)
let crossed q first ~out ~into =
  let now i =
    let i = if out >= 0 && i > out then i - 1 else i in
    if into >= 0 && i >= into then i + 1 else i
  in
  let at i =
    if i < 0 || i >= Array.length first || i = out || in_window q i = in_window q (now i) then None
    else Some (if in_window q i then Either.Left (gone first.(i).id first.(i).doc) else Right (added first.(i)))
  in
  List.partition_map Fun.id (List.filter_map at (List.sort_uniq Int.compare [ q.skip - 1; q.skip; wanted q - 1; wanted q ]))

let shown_at q i rows = if in_window q i then Some rows.(i).doc else None

let move_in_window q ~first ~more id now =
  let out = place_of first id in
  let rest = if out < 0 then first else without out first in
  let kept = Array.length rest in
  let into =
    match now with
    (* what comes behind the last one that is known may have others before it *)
    | Some row when not (more && (kept = 0 || compare_rows q row rest.(kept - 1) > 0)) -> find_place q row rest
    | _ -> -1
  in
  let next = match now with Some row when into >= 0 -> with_ row into rest | _ -> rest in
  if more && Array.length next < wanted q then raise Read_again;
  let leave, come = crossed q first ~out ~into in
  let moves = leave @ move id (shown_at q out first) (shown_at q into next) @ come in
  let let_go = if out >= 0 && into < 0 then [ id ] else [] in
  if Array.length next <= most q then { shown = First { first = next; more }; moves; let_go }
  else { shown = First { first = Array.sub next 0 (most q); more = true }; moves; let_go = next.(most q).id :: let_go }

let change_window q ~first ~more id now =
  let at = place_of first id in
  match now with
  | None when at < 0 -> { shown = First { first; more }; moves = []; let_go = [] }
  | Some row when at >= 0 && compare_rows q row first.(at) = 0 ->
    let next = Array.copy first in
    next.(at) <- row;
    { shown = First { first = next; more }; moves = move id (shown_at q at first) (shown_at q at next); let_go = [] }
  | _ -> move_in_window q ~first ~more id now

(* A document for which the query would be refused, one that cannot be sorted for example, is not shown. *)
let found q make = function
  | Some doc -> ( try if Matcher.matches q.selector doc then Some (make doc) else None with Refused.Refused _ -> None)
  | None -> None

let change q shown ~id ~place ~before ~after =
  if Option.is_some (Matcher.text q.selector) then raise Read_again;
  let row doc = row q (place, doc) in
  match shown with
  | Not_kept -> { shown; moves = move id (found q (project q) before) (found q (project q) after); let_go = [] }
  | All all -> (
    let was = Option.map (fun r -> r.doc) (Ids.find_opt id all) in
    match found q row after with
    | None when was = None -> { shown; moves = []; let_go = [] }
    | None -> { shown = All (Ids.remove id all); moves = move id was None; let_go = [ id ] }
    | Some now -> { shown = All (Ids.add id now all); moves = move id was (Some now.doc); let_go = [] })
  | First { first; more } -> change_window q ~first ~more id (found q row after)
