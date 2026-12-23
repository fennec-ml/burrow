open Burrow
open Query

type use = { mutable ops : int; since : float }
type t = (string, (string, use) Hashtbl.t) Hashtbl.t

let started = Unix.gettimeofday ()
let none () = Hashtbl.create 16

let of_collection t collection =
  match Hashtbl.find_opt t collection with
  | Some uses -> uses
  | None -> let uses = Hashtbl.create 4 in Hashtbl.replace t collection uses; uses

(* what a scan reads by, if that is an index: the documents lie by their [_id] *)
let index_of (scan : Plan.about Plan.scan) =
  match scan.source with
  | Entries index -> Some index.spec.name
  | Records -> if Plan.is_everything scan then None else Some Key.id.name

let indexes_of (plan : _ Plan.t) =
  let by_distance = Option.map (fun (nearest : Plan.about Plan.nearest) -> nearest.index.spec.name) plan.nearest in
  List.sort_uniq String.compare (Option.to_list by_distance @ List.filter_map index_of plan.scans)

let note t (look : Effort.look) =
  match indexes_of look.plan with
  | [] -> ()
  | names ->
    let uses = of_collection t look.uuid in
    let one name =
      match Hashtbl.find_opt uses name with
      | Some use -> use.ops <- use.ops + look.times
      | None -> Hashtbl.replace uses name { ops = look.times; since = started }
    in
    List.iter one names

let made t ~collection name = Hashtbl.replace (of_collection t collection) name { ops = 0; since = Unix.gettimeofday () }
let gone t ~collection = Hashtbl.remove t collection

let of_ t ~collection name =
  let use = Option.bind (Hashtbl.find_opt t collection) (fun uses -> Hashtbl.find_opt uses name) in
  Option.value ~default:{ ops = 0; since = started } use
