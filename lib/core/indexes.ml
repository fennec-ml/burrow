open Query

type index = { spec : Key.spec; entries : Entries.t; opened : int  (** how many documents have an array here *) }
type found = { places : int Seq.t option; sorted : bool; exact : bool; count : unit -> int; stages : unit -> Bson.t }

type t = {
  all : index list;
  move : at:int -> before:Bson.t option -> after:Bson.t option -> t;
  find : ids:Entries.t -> doc:(int -> Bson.t) -> Matcher.t -> Sorter.t -> wanted:int -> found;
}

let specs t = List.map (fun i -> i.spec) t.all

(* ---- writing ---------------------------------------------------------------------------------- *)

let moved ~at ~before ~after ({ spec; entries; opened } as index) =
  match (before, after) with
  | Some a, Some b when Key.untouched spec a b -> index
  | _ ->
    let of_doc = Option.fold ~none:Key.none ~some:(Key.entries spec) in
    let was = of_doc before and is = of_doc after in
    let gained = Key.minus is.keys was.keys in
    let check doc key = if Entries.find key entries <> None then Refused.duplicate ~index:spec.name (Key.values spec doc ~of_key:(String.equal key)) in
    if spec.unique then Option.iter (fun doc -> List.iter (check doc) gained) after;
    let rest = List.fold_left (fun all key -> Entries.remove key at all) entries (Key.minus was.keys is.keys) in
    { spec; entries = List.fold_left (fun all key -> Entries.add key at all) rest gained; opened = opened + Bool.to_int is.opened - Bool.to_int was.opened }

(* ---- reading ---------------------------------------------------------------------------------- *)

(* an index with more fields than the order has gives those that are equal in it by the others *)
let rec equal_as_inserted key same places () =
  match places () with
  | Seq.Nil -> Seq.Nil
  | Cons (first, _) ->
    let k = key first in
    let group = Seq.take_while (fun at -> same k (key at)) places and rest = Seq.drop_while (fun at -> same k (key at)) places in
    Seq.append (List.to_seq (List.sort Int.compare (List.of_seq group))) (equal_as_inserted key same rest) ()

let find all ~ids ~doc selector order ~wanted =
  let table (scan : _ Plan.scan) = match scan.source with Records -> ids | Entries i -> i.entries in
  let count scan = Entries.count (table scan) scan and read scan = Entries.read (table scan) scan in
  let choice : _ Plan.collection =
    { indexes = all;
      facts = (fun i -> { spec = i.spec; multikey = i.opened > 0; cut = false });
      long_ids = false;
      by_id = true;
      by_insertion = true;
      count = (fun scan ~most:_ -> count scan) }
  in
  let { Plan.scans; sorted; loose; exact; _ } as plan = Plan.choose choice selector order ~wanted in
  let as_inserted () = List.to_seq (List.sort_uniq Int.compare (List.of_seq (Seq.concat_map read (List.to_seq scans)))) () in
  let places =
    match scans with
    | [ ({ source = Records; _ } as scan) ] when Plan.is_everything scan && not (sorted && Sorter.fields order <> []) -> None
    | [ scan ] when loose -> Some (equal_as_inserted (fun at -> Sorter.key order (doc at)) (fun a b -> Sorter.compare_keys order a b = 0) (read scan))
    | [ scan ] when sorted -> Some (read scan)
    | _ -> Some as_inserted
  in
  { places; sorted; exact; count = (fun () -> List.fold_left (fun n scan -> n + count scan) 0 scans); stages = (fun () -> Plan.explain choice plan) }

(* ---- the whole ---------------------------------------------------------------------------------- *)

let rec make all = { all; move = (fun ~at ~before ~after -> make (List.map (moved ~at ~before ~after) all)); find = find all }

let add t spec docs =
  let enter index (at, doc) = moved ~at ~before:None ~after:(Some doc) index in
  make (Seq.fold_left enter { spec; entries = Entries.empty; opened = 0 } docs :: Option.fold ~none:[] ~some:(fun t -> t.all) t)

let drop t name = match List.filter (fun i -> i.spec.name <> name) t.all with [] -> None | all -> Some (make all)
