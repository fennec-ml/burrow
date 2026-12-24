open Query
module Paths = Map.Make (String)

type index = {
  spec : Key.spec;
  entries : Entries.t;
  arrays : int list;  (** as {!Plan.about} has it; what was there once stays *)
  noted : int Paths.t;  (** and of an index on [$**] what is known of its paths, see {!Wildcard.note} *)
  words : Text_entries.t option;
}
type found = { docs : (int * Bson.t) Seq.t; sorted : bool; exact : bool; count : unit -> int; stages : unit -> Bson.t }

type t = {
  all : index list;
  move : at:int -> before:Bson.t option -> after:Bson.t option -> t;
  find :
    collation:Collation.t option -> ids:Entries.t -> docs:Docs.t -> ?scored:bool -> Matcher.t -> Sorter.t -> reading:bool -> wanted:int -> found option;
}

let specs t = List.map (fun i -> i.spec) t.all
let text t = List.find_map (fun i -> i.spec.text) t.all

(* ---- writing ---------------------------------------------------------------------------------- *)

let moved ~at ~before ~after { spec; entries; arrays; noted; words } =
  let was, is = Key.change spec before after in
  let gained = Key.minus is.keys was.keys in
  let rest = List.fold_left (fun all key -> Entries.remove key at all) entries (Key.minus was.keys is.keys) in
  let add all key =
    try Entries.add ~alone:spec.unique key at all with
    | Entries.Taken -> Key.duplicate spec (Option.fold ~none:[] ~some:(Key.values spec ~of_key:(String.equal key)) after)
  in
  let note noted (path, what) = Paths.update path (fun known -> Some (what lor Option.value ~default:0 known)) noted in
  { spec; entries = List.fold_left add rest gained; arrays = (if is.arrays = [] then arrays else List.map2 ( lor ) arrays is.arrays);
    noted = List.fold_left note noted is.paths; words = Option.map (fun words -> Text_entries.moved spec words ~at ~before ~after) words }

let move all ~at ~before ~after =
  let touches = match (before, after) with Some a, Some b -> Key.touches a b | _ -> Fun.const true in
  List.map (fun index -> if touches index.spec then moved ~at ~before ~after index else index) all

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

(* one path of an index on [$**] *)
let on_path i view =
  let known path = Option.value ~default:0 (Paths.find_opt path i.noted) in
  Option.map (fun (spec, arrays, _) -> { i with spec; arrays }) (Key.on_path i.spec ~known view)

exception Too_many

let rec no_more_than most docs () =
  match docs () with Seq.Cons _ when most = 0 -> raise Too_many | Cons (one, rest) -> Seq.Cons (one, no_more_than (most - 1) rest) | Nil -> Nil

let rec find all ~collation ~ids ~docs ?scored selector order ~reading ~wanted =
  let table (scan : _ Plan.scan) = match scan.source with Records -> ids | Entries i -> i.entries in
  let count scan = Entries.count (table scan) scan in
  let choice : _ Plan.collection =
    { collation;
      indexes = all;
      insisted = false;
      about = (fun i -> { spec = i.spec; arrays = i.arrays; cut = false });
      on_path;
      by_id = true;
      long_ids = false;
      ties_by_id = false;
      as_inserted = true;
      by_entries = false;
      documents = Entries.size ids;
      estimate = count;
      tried = (fun _ ~entries ~steps:_ -> { read = entries; fit = entries });
      costs = { lying = 10; tested = 1; fetched = 25; asked = 0; placed = 8; compared = 6; sorted = 40 } }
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
      match find all ~collation ~ids ~docs selector Sorter.none ~reading ~wanted with
      | Some found -> Seq.filter matches found.docs
      | None -> Docs.to_seq (Matcher.matches selector) docs
    in
    let of_texts = Text_entries.answers (Option.get words.index.words) docs words ~scored:(scored = Some true) in
    let all () = List.of_seq (once (Seq.append of_texts (Option.fold ~none:Seq.empty ~some:of_branches others))) in
    let docs () = List.to_seq (List.sort (fun (a, _) (b, _) -> Int.compare a b) (all ())) () in
    Some { docs; sorted = false; exact = true; count = (fun () -> Seq.length docs); stages }
  | _ when is_all scans && not (sorted && Sorter.fields order <> []) -> None
  | Some (most, other) ->
    let first () = List.of_seq (Seq.take wanted (in_order ~most)) in
    let others () = Sorter.sort_by ~limit:wanted order snd (matching (as_inserted (Lazy.force other).scans)) in
    found ~sorted:true ~asked:true (fun () -> List.to_seq (try first () with Too_many -> others ()) ())
  | None -> if sorted then found ~sorted ~asked:true (in_order ~most:max_int) else found ~sorted ~asked:exact (as_inserted scans)

(* ---- the whole ---------------------------------------------------------------------------------- *)

let rec make all = { all; move = (fun ~at ~before ~after -> make (move all ~at ~before ~after)); find = find all }

let add t (spec : Key.spec) docs =
  let words = Text_entries.none spec in
  let empty = { spec; entries = Entries.empty; arrays = List.map (fun _ -> 0) spec.fields; noted = Paths.empty; words } in
  let enter index (at, doc) = moved ~at ~before:None ~after:(Some doc) index in
  (* many texts at once are less work, but where none may come twice each is looked at by itself *)
  let filled =
    match words with
    | Some words when not spec.unique -> { empty with words = Some (Text_entries.enter spec words docs) }
    | _ -> Seq.fold_left enter empty docs
  in
  make (Option.fold ~none:[] ~some:(fun t -> t.all) t @ [ filled ])

let drop t name = match List.filter (fun i -> i.spec.name <> name) t.all with [] -> None | all -> Some (make all)
