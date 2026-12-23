open Query

type index = { spec : Key.spec; entries : Entries.t; opened : int  (** how many documents have an array here *) }
type found = { docs : (int * Bson.t) Seq.t; sorted : bool; exact : bool; count : unit -> int; stages : unit -> Bson.t }

type t = {
  all : index list;
  move : at:int -> before:Bson.t option -> after:Bson.t option -> t;
  find : ids:Entries.t -> docs:Docs.t -> Matcher.t -> Sorter.t -> wanted:int -> found option;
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
let rec equal_as_inserted order docs () =
  match docs () with
  | Seq.Nil -> Seq.Nil
  | Cons ((_, first), _) ->
    let key = Sorter.key order first in
    let equal (_, doc) = Sorter.compare_keys order key (Sorter.key order doc) = 0 in
    let group = List.sort (fun (a, _) (b, _) -> Int.compare a b) (List.of_seq (Seq.take_while equal docs)) in
    Seq.append (List.to_seq group) (equal_as_inserted order (Seq.drop_while equal docs)) ()

(* [doc] of each place, once, though a document can have several entries. If many of all are among them, a bit for each place is
   quicker than sorting. *)
let as_inserted doc each ~many ~next =
  if not many then begin
    let places = ref [] in
    each (fun at -> places := at :: !places);
    List.map doc (List.sort_uniq Int.compare !places)
  end
  else begin
    let marks = Bytes.make ((next / 8) + 1) '\000' in
    each (fun at -> Bytes.set_uint8 marks (at lsr 3) (Bytes.get_uint8 marks (at lsr 3) lor (1 lsl (at land 7))));
    let rec down at behind =
      if at < 0 then behind
      else
        match Bytes.get_uint8 marks (at lsr 3) land ((2 lsl (at land 7)) - 1) with
        | 0 -> down ((at lor 7) - 8) behind
        | bits -> down (at - 1) (if bits lsr (at land 7) = 1 then doc at :: behind else behind)
    in
    down next []
  end

let find all ~ids ~docs selector order ~wanted =
  let table (scan : _ Plan.scan) = match scan.source with Records -> ids | Entries i -> i.entries in
  let count scan = Entries.count (table scan) scan in
  let choice : _ Plan.collection =
    { indexes = all;
      facts = (fun i -> { spec = i.spec; multikey = i.opened > 0; cut = false });
      long_ids = false;
      by_insertion = true;
      count = (fun scan ~most:_ -> count scan) }
  in
  let { Plan.scans; sorted; loose; exact; _ } as plan = Plan.choose choice selector order ~wanted in
  let doc at = (at, Docs.find docs at) in
  let count () = List.fold_left (fun n scan -> n + count scan) 0 scans and next = Docs.next docs in
  let each f = List.iter (fun scan -> Entries.iter f (table scan) scan) scans in
  let found docs = Some { docs; sorted; exact; count; stages = (fun () -> Plan.explain choice plan) } in
  match scans with
  | [ ({ source = Records; _ } as scan) ] when Plan.is_everything scan && not (sorted && Sorter.fields order <> []) -> None
  | [ scan ] when loose -> found (equal_as_inserted order (Entries.read (table scan) doc scan))
  | [ scan ] when sorted -> found (Entries.read (table scan) doc scan)
  | _ -> found (fun () -> List.to_seq (as_inserted doc each ~many:(count () > next / 64) ~next) ())

(* ---- the whole ---------------------------------------------------------------------------------- *)

let rec make all = { all; move = (fun ~at ~before ~after -> make (List.map (moved ~at ~before ~after) all)); find = find all }

let add t spec docs =
  let enter index (at, doc) = moved ~at ~before:None ~after:(Some doc) index in
  make (Seq.fold_left enter { spec; entries = Entries.empty; opened = 0 } docs :: Option.fold ~none:[] ~some:(fun t -> t.all) t)

let drop t name = match List.filter (fun i -> i.spec.name <> name) t.all with [] -> None | all -> Some (make all)
