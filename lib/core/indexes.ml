open Query

type index = { spec : Key.spec; entries : Entries.t; arrays : int list  (** as {!Plan.about} has it; what was there once stays *) }
type found = { places : int Seq.t option; sorted : bool; exact : bool; count : unit -> int; stages : unit -> Bson.t }

type t = {
  all : index list;
  move : at:int -> before:Bson.t option -> after:Bson.t option -> t;
  find : ids:Entries.t -> doc:(int -> Bson.t) -> Matcher.t -> Sorter.t -> wanted:int -> found;
}

let specs t = List.map (fun i -> i.spec) t.all

(* ---- writing ---------------------------------------------------------------------------------- *)

let moved ~at ~before ~after ({ spec; entries; arrays } as index) =
  match (before, after) with
  | Some a, Some b when Key.untouched spec a b -> index
  | _ ->
    let of_doc = Option.fold ~none:Key.none ~some:(Key.entries spec) in
    let was = of_doc before and is = of_doc after in
    let gained = Key.minus is.keys was.keys in
    let check doc key = if Entries.find key entries <> None then Refused.duplicate ~index:spec.name (Key.values spec doc ~of_key:(String.equal key)) in
    if spec.unique then Option.iter (fun doc -> List.iter (check doc) gained) after;
    let rest = List.fold_left (fun all key -> Entries.remove key at all) entries (Key.minus was.keys is.keys) in
    { spec; entries = List.fold_left (fun all key -> Entries.add key at all) rest gained; arrays = (if is.arrays = [] then arrays else List.map2 ( lor ) arrays is.arrays) }

(* ---- reading ---------------------------------------------------------------------------------- *)

(* the first time that each comes up *)
let once places () =
  let seen = Hashtbl.create 64 in
  Seq.filter (fun at -> (not (Hashtbl.mem seen at)) && (Hashtbl.add seen at (); true)) places ()

(* an index with more fields than the order has gives those that are equal in it by the others *)
let rec equal_as_inserted key same places () =
  match places () with
  | Seq.Nil -> Seq.Nil
  | Cons (first, _) ->
    let k = key first in
    let group = Seq.take_while (fun at -> same k (key at)) places and rest = Seq.drop_while (fun at -> same k (key at)) places in
    Seq.append (List.to_seq (List.sort Int.compare (List.of_seq group))) (equal_as_inserted key same rest) ()

(* the first of them, if they are among so many *)
let soon matches ~wanted ~most places =
  let rec go found left most places =
    if left = 0 then Some (List.rev found)
    else
      match places () with
      | Seq.Nil -> Some (List.rev found)
      | Cons _ when most = 0 -> None
      | Cons (at, rest) -> if matches at then go (at :: found) (left - 1) (most - 1) rest else go found left (most - 1) rest
  in
  go [] wanted most places

let find all ~ids ~doc selector order ~wanted =
  let table (scan : _ Plan.scan) = match scan.source with Records -> ids | Entries i -> i.entries in
  let count scan = Entries.count (table scan) scan in
  let choice : _ Plan.collection =
    { indexes = all;
      about = (fun i -> { spec = i.spec; arrays = i.arrays; cut = false });
      by_id = true;
      long_ids = false;
      ties_by_id = false;
      as_inserted = true;
      by_distance = false;
      documents = Entries.size ids;
      estimate = count }
  in
  let as_inserted scans () = List.to_seq (List.sort_uniq Int.compare (List.of_seq (Seq.concat_map (fun s -> Entries.read [ (table s, s) ]) (List.to_seq scans)))) () in
  let in_order (plan : _ Plan.t) =
    let places = Entries.read (List.map (fun s -> (table s, s)) plan.scans) in
    let places = if List.exists (fun (s : _ Plan.scan) -> s.once) plan.scans then once places else places in
    if plan.loose then equal_as_inserted (fun at -> Sorter.key order (doc at)) (fun a b -> Sorter.compare_keys order a b = 0) places else places
  in
  let plan = Plan.choose choice selector order ~reading:true ~wanted in
  (* the values in a key are not looked at here *)
  let exact = plan.exact && List.for_all (fun (s : _ Plan.scan) -> s.values = []) plan.scans in
  let count () =
    match plan.scans with [ s ] when not s.once -> count s | scans -> Seq.length (as_inserted scans)
  in
  let stages () = Plan.explain choice plan in
  match plan with
  | { scans = [ ({ source = Records; _ } as scan) ]; _ } when Plan.is_everything scan && not (plan.sorted && Sorter.fields order <> []) ->
    { places = None; sorted = plan.sorted; exact; count; stages }
  | { instead = Some (most, other); _ } ->
    let matches at = Matcher.matches selector (doc at) in
    let places () =
      match soon matches ~wanted ~most (in_order plan) with
      | Some found -> List.to_seq found ()
      | None -> List.to_seq (Sorter.sort_by ~limit:wanted order doc (Seq.filter matches (as_inserted other.scans))) ()
    in
    { places = Some places; sorted = true; exact = true; count; stages }
  | { scans; sorted; _ } -> { places = Some (if sorted then in_order plan else as_inserted scans); sorted; exact; count; stages }

(* ---- the whole ---------------------------------------------------------------------------------- *)

let rec make all = { all; move = (fun ~at ~before ~after -> make (List.map (moved ~at ~before ~after) all)); find = find all }

let add t spec docs =
  let enter index (at, doc) = moved ~at ~before:None ~after:(Some doc) index in
  make (Seq.fold_left enter { spec; entries = Entries.empty; arrays = List.map (fun _ -> 0) spec.fields } docs :: Option.fold ~none:[] ~some:(fun t -> t.all) t)

let drop t name = match List.filter (fun i -> i.spec.name <> name) t.all with [] -> None | all -> Some (make all)
