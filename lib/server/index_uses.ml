open Burrow
open Query

type use = { mutable ops : int; since : float }
type scans = { mutable total : int; mutable tails : int }
type uses = { indexes : (string, use) Hashtbl.t; whole : scans }
type t = { started : float; collections : (string, uses) Hashtbl.t }

let none ~since = { started = since; collections = Hashtbl.create 16 }

let of_collection t collection =
  match Hashtbl.find_opt t.collections collection with
  | Some uses -> uses
  | None ->
    let uses = { indexes = Hashtbl.create 4; whole = { total = 0; tails = 0 } } in
    Hashtbl.replace t.collections collection uses;
    uses

let is_whole (scan : _ Plan.scan) = scan.source = Records && Plan.is_everything scan

(* what a scan reads by, if that is an index: the documents lie by their [_id] *)
let index_of (scan : Plan.about Plan.scan) =
  match scan.source with
  | Entries index -> Some index.spec.name
  | Records -> if is_whole scan then None else Some Key.id.name

let indexes_of (plan : _ Plan.t) =
  let by_distance = Option.map (fun (nearest : Plan.about Plan.nearest) -> nearest.index) plan.nearest in
  let of_words = Option.map (fun (text : Plan.about Plan.searched) -> text.words.index) plan.text in
  let names = List.map (fun (index : Plan.about) -> index.spec.name) (Option.to_list by_distance @ Option.to_list of_words) in
  List.sort_uniq String.compare (names @ List.filter_map index_of plan.scans)

let note t ~tailable (look : Effort.look) =
  let uses = of_collection t look.uuid in
  let of_index name =
    match Hashtbl.find_opt uses.indexes name with
    | Some use -> use.ops <- use.ops + look.times
    | None -> Hashtbl.replace uses.indexes name { ops = look.times; since = t.started }
  in
  List.iter of_index (indexes_of look.plan);
  if List.exists is_whole look.plan.scans then begin
    uses.whole.total <- uses.whole.total + look.times;
    if tailable then uses.whole.tails <- uses.whole.tails + look.times
  end

let made t ~collection name = Hashtbl.replace (of_collection t collection).indexes name { ops = 0; since = Unix.gettimeofday () }
let gone t ~collection = Hashtbl.remove t.collections collection

let of_ t ~collection name =
  let use = Option.bind (Hashtbl.find_opt t.collections collection) (fun uses -> Hashtbl.find_opt uses.indexes name) in
  Option.value ~default:{ ops = 0; since = t.started } use

let none_of_them t ~collection = Option.fold ~none:{ total = 0; tails = 0 } ~some:(fun uses -> uses.whole) (Hashtbl.find_opt t.collections collection)
