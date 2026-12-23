open Query

type index = {
  spec : Key.spec;
  entries : Entries.t;
  arrays : int list;  (** as {!Plan.about} has it; what was there once stays *)
  words : Text_index.memory option;  (** of texts, by the place of their document *)
}
type found = { docs : (int * Bson.t) Seq.t; sorted : bool; exact : bool; count : unit -> int; stages : unit -> Bson.t }

type t = {
  all : index list;
  move : at:int -> before:Bson.t option -> after:Bson.t option -> t;
  find : ids:Entries.t -> docs:Docs.t -> ?scored:bool -> Matcher.t -> Sorter.t -> reading:bool -> wanted:int -> found option;
}

let specs t = List.map (fun i -> i.spec) t.all

(* ---- writing ---------------------------------------------------------------------------------- *)

let place_id = string_of_int

(* a text index with the words of a document that has changed, or of all that there are *)
let told index ~at ~before ~after =
  match (index.spec.text, index.words) with
  | Some text, Some words -> (
    match Key.text_change index.spec text ~id:(place_id at) ?before ?after () with
    | None -> index
    | Some now -> { index with words = Some (words.edited (fun table -> text.write table ~gone:[ place_id at ] ~come:(Option.to_list now))) })
  | _ -> index

let told_all index docs =
  match (index.spec.text, index.words) with
  | Some text, Some words ->
    let come = List.of_seq (Seq.filter_map (fun (at, doc) -> Key.text_document index.spec text ~id:(place_id at) doc) docs) in
    { index with words = Some (words.edited (fun table -> text.write table ~gone:[] ~come)) }
  | _ -> index

let moved ~at ~before ~after ({ spec; entries; arrays; _ } as index) =
  match (before, after) with
  | Some a, Some b when Key.untouched spec a b -> index
  | _ ->
    let of_doc = Option.fold ~none:Key.none ~some:(Key.entries spec) in
    let was = of_doc before and is = of_doc after in
    let gained = Key.minus is.keys was.keys in
    let check doc key = if Entries.find key entries <> None then Refused.duplicate ~index:spec.name (Key.values spec doc ~of_key:(String.equal key)) in
    if spec.unique then Option.iter (fun doc -> List.iter (check doc) gained) after;
    let rest = List.fold_left (fun all key -> Entries.remove key at all) entries (Key.minus was.keys is.keys) in
    let index = told index ~at ~before ~after in
    { index with
      entries = List.fold_left (fun all key -> Entries.add key at all) rest gained;
      arrays = (if is.arrays = [] then arrays else List.map2 ( lor ) arrays is.arrays) }

(* ---- reading ---------------------------------------------------------------------------------- *)

(* the first time that each comes up *)
let once docs () =
  let seen = Hashtbl.create 64 in
  Seq.filter (fun (at, _) -> (not (Hashtbl.mem seen at)) && (Hashtbl.add seen at (); true)) docs ()

(* an index with more fields than the order has gives those that are equal in it by the others *)
let equal_as_inserted order docs () =
  let as_inserted equal = List.to_seq (List.sort (fun (a, _) (b, _) -> Int.compare a b) equal) in
  let rec go key equal docs =
    match docs () with
    | Seq.Nil -> as_inserted equal ()
    | Cons (((_, doc) as placed), docs) ->
      let next = Sorter.key order doc in
      if equal = [] || Sorter.compare_keys order key next = 0 then go next (placed :: equal) docs
      else Seq.append (as_inserted equal) (fun () -> go next [ placed ] docs) ()
  in
  go [] [] docs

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

exception Too_many

let rec no_more_than most docs () =
  match docs () with Seq.Cons _ when most = 0 -> raise Too_many | Cons (one, rest) -> Seq.Cons (one, no_more_than (most - 1) rest) | Nil -> Nil

(* what a [$text] finds, and after that the other branches of its [$or] *)
let answers docs ({ index; search; prefix; beside } : index Text_way.t) ~scored others () =
  let document id = Docs.find docs (int_of_string id) in
  let lookup = { Text_index.table = (Option.get index.words).table; document = (fun id -> Some (document id)); passed = 0 } in
  let answer ({ id; score; _ } : Text_index.found) =
    let doc = document id in
    if Matcher.matches beside doc then Some (int_of_string id, if scored then Scored.put score doc else doc) else None
  in
  let found = Seq.unfold (fun (reading : Text_index.reading) -> reading.next lookup) (search.all ~prefix ~scored) in
  let all = List.of_seq (once (Seq.append (Seq.filter_map answer found) others)) in
  List.to_seq (List.sort (fun (a, _) (b, _) -> Int.compare a b) all) ()

let rec find all ~ids ~docs ?scored selector order ~reading ~wanted =
  let table (scan : _ Plan.scan) = match scan.source with Records -> ids | Entries i -> i.entries in
  let count scan = Entries.count (table scan) scan in
  let choice : _ Plan.collection =
    { indexes = all;
      insisted = false;
      about = (fun i -> { spec = i.spec; arrays = i.arrays; cut = false });
      by_id = true;
      long_ids = false;
      ties_by_id = false;
      as_inserted = true;
      by_distance = false;
      documents = Entries.size ids;
      estimate = count;
      costs = { lying = 10; fetched = 25; placed = 8; sorted = 60 } }
  in
  let { Plan.scans; text; sorted; loose; instead; _ } as plan = Plan.choose choice selector order ~reading ~wanted in
  let doc at = (at, Docs.find docs at) and next = Docs.next docs in
  let is_all = function [ ({ Plan.source = Records; _ } as scan) ] -> Plan.is_everything scan | _ -> false in
  let as_inserted scans () =
    let each f = List.iter (fun scan -> Entries.iter f (table scan) scan) scans in
    let many = List.fold_left (fun n scan -> n + count scan) 0 scans > next / 64 in
    if is_all scans then Docs.to_seq (Fun.const true) docs () else List.to_seq (as_inserted doc each ~many ~next) ()
  in
  let matching docs = Seq.filter (fun (_, doc) -> Matcher.matches selector doc) docs in
  (* Nobody looks at the later values in a key here, for the document is at hand. So others are among those that are meant, and with
     arrays these come up at other values, too. *)
  let unasked = List.exists (fun (s : _ Plan.scan) -> s.values <> []) scans in
  let strays = unasked && List.exists (fun (s : _ Plan.scan) -> match s.source with Entries i -> List.exists (( <> ) 0) i.arrays | Records -> false) scans in
  let exact = plan.exact && not unasked in
  let in_order ~most =
    let docs = Entries.read (List.map (fun s -> (table s, s)) scans) doc in
    let docs = if most = max_int then docs else no_more_than most docs in
    let docs = if strays || List.exists (fun (s : _ Plan.scan) -> s.once) scans then once docs else docs in
    let docs = if exact then docs else matching docs in
    if strays || loose then equal_as_inserted order docs else docs
  in
  let stages () = Plan.explain choice plan in
  let found ~sorted ~asked docs =
    let count () = match scans with [ s ] when exact && not s.once -> count s | _ -> Seq.length docs in
    Some { docs; sorted; exact = asked; count; stages }
  in
  match instead with
  | _ when Option.is_some text ->
    let { Plan.words; others } = Option.get text in
    let of_branches (selector, _) =
      let matches (_, doc) = Matcher.matches selector doc in
      match find all ~ids ~docs selector Sorter.none ~reading ~wanted with
      | Some found -> Seq.filter matches found.docs
      | None -> Docs.to_seq (Matcher.matches selector) docs
    in
    let docs = answers docs words ~scored:(scored = Some true) (Option.fold ~none:Seq.empty ~some:of_branches others) in
    Some { docs; sorted = false; exact = true; count = (fun () -> Seq.length docs); stages }
  | _ when is_all scans && not (sorted && Sorter.fields order <> []) -> None
  | Some (most, other) ->
    let first () = List.of_seq (Seq.take wanted (in_order ~most)) in
    let others () = Sorter.sort_by ~limit:wanted order snd (matching (as_inserted other.scans)) in
    found ~sorted:true ~asked:true (fun () -> List.to_seq (try first () with Too_many -> others ()) ())
  | None -> if sorted then found ~sorted ~asked:true (in_order ~most:max_int) else found ~sorted ~asked:exact (as_inserted scans)

(* ---- the whole ---------------------------------------------------------------------------------- *)

let rec make all = { all; move = (fun ~at ~before ~after -> make (List.map (moved ~at ~before ~after) all)); find = find all }

let add t (spec : Key.spec) docs =
  let words = Option.map (fun (text : Text_index.t) -> text.memory) spec.text in
  let empty = { spec; entries = Entries.empty; arrays = List.map (fun _ -> 0) spec.fields; words } in
  let enter index (at, doc) = moved ~at ~before:None ~after:(Some doc) index in
  (* many texts at once are less work, but where none may come twice each is looked at by itself *)
  let index = if words = None || spec.unique then Seq.fold_left enter empty docs else told_all empty docs in
  make (index :: Option.fold ~none:[] ~some:(fun t -> t.all) t)

let drop t name = match List.filter (fun i -> i.spec.name <> name) t.all with [] -> None | all -> Some (make all)
