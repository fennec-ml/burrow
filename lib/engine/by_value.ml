open Query

(* How values lead to documents. [key] is where one leads to, if its entries say all about who has it, and [several]: more than one of them can be of the
   same document. *)
type leading = { plan : Way.plan; entries : Store.db option; key : Bson.t -> string option; several : bool }

(* If some keys come more than once, what is found for one that comes again is kept. Each has its place, and takes it from the one before it. *)
type known = { asked : string array; found : Raw.t list option array; mutable room : int }

let nothing = { asked = [||]; found = [||]; room = 0 }
let most_known = 1 lsl 16

type t = {
  leading : Bson.t -> leading option;
  find : leading -> goes_on:(int -> bool) -> string array -> Raw.t list array;
  decode : Raw.t -> Bson.t;
  mutable begun : leading option option;  (* not before somebody asks *)
  mutable at_once : int;
  mutable each : int;  (* so many bytes were found for one *)
  mutable known : known;
}

(* What was found is held until all that have asked have got theirs. The values made of so much have died before OCaml's collector comes for them, and more
   at once would take no less time for each. *)
let most_bytes = 1 lsl 17
let most = 256

(* An array can be there by its elements, and a pattern asks for what matches it. *)
let can_be_key : Bson.t -> bool = function Array _ | Regex _ -> false | _ -> true

(* The only range that a plan reads, if it says all about who has a value. *)
let only_range ~is_exact (plan : Way.plan) =
  match plan with
  | { scans = [ { source; runs = [ { ranges = [ (range, _) ]; _ } ]; values = []; backwards = false; turns = 0; _ } ]; each = 0; instead = None; exact; _ }
    when exact || not is_exact ->
    Some (source, range, exact)
  | _ -> None

let leading (w : _ Catalog.work) (c : Catalog.collection) ?collation ~is_exact (planned : Bson.t -> Way.plan) v =
  let entries_of = function Plan.Records -> None | Entries i -> Some (Catalog.to_read w i) in
  let from source ~collation:its ~several encode plan =
    let whole = Index.whole source and alike = Collation.same its collation and entries = entries_of source in
    let key v = let key = encode v in if String.length key <= whole then Some key else None in
    (* it has those without the field too, and whether that is what is asked only a plan can say *)
    let has_null =
      lazy
        (match only_range ~is_exact:true (planned Null) with
         | Some (its, range, _) -> entries_of its = entries && range = Plan.point (encode Bson.Null)
         | None -> false)
    in
    let key : Bson.t -> string option = function
      | Null -> if Lazy.force has_null then key Bson.Null else None
      | v -> if can_be_key v && (alike || not (Collation.has_text v)) then key v else None
    in
    { plan; entries; key; several }
  in
  let plan = planned v in
  let of_range ((source : Catalog.index Plan.source), range, exact) =
    let found =
      match source with
      | Records -> Some (from source ~collation:c.collation ~several:false (Index.id ?collation:c.collation) plan)
      (* two values can have the same hash, and nobody would look at them again *)
      | Entries ({ spec = { kind = Ordered | Hashed; partial = None; wildcard = None; _ }; of_rows = false; _ } as i)
        when exact || i.spec.kind = Ordered ->
        Some (from source ~collation:i.spec.collation ~several:(List.exists (( <> ) 0) i.arrays) (fun v -> Key.key i.spec [ v ]) plan)
      | Entries _ -> None
    in
    (* and is about nothing else than this value *)
    Option.bind found (fun found -> match found.key v with Some key when Plan.point key = range -> Some found | _ -> None)
  in
  Option.bind (only_range ~is_exact plan) of_range

let count found = Array.fold_left (fun n raws -> n + List.length raws) 0 found

let make (w : _ Catalog.work) (c : Catalog.collection) records ?collation ?only ?meets ~plan () =
  let way = ref None in
  (* it is followed once for each value *)
  let followed leading times =
    match !way with
    | Some way -> Way.asked_again way times; way
    | None -> let it = Way.again w c leading.plan in way := Some it; Way.asked_again it (times - 1); it
  in
  let find leading ~goes_on keys =
    let found = Store.keyed w.txn ~records ?entries:leading.entries ~pace:(fun () -> Catalog.keep_pace w) ~most:most_bytes ~goes_on keys in
    let way = followed leading (Array.length found) and n = count found in
    Way.passed way n ~documents:n;
    let found = match meets with None -> found | Some meets -> Array.map (List.filter meets) found in
    Way.matched way (count found);
    found
  in
  let leading = leading w c ?collation ~is_exact:(Option.is_none meets) plan in
  { leading; find; decode = Raw.decode ?only; begun = None; at_once = 1; each = 1; known = nothing }

let at_once t = t.at_once

(* each document the first time that it comes up; it lies where it lies *)
let once raws =
  let seen = Hashtbl.create 16 in
  List.filter (fun (raw : Raw.t) -> (not (Hashtbl.mem seen raw.at)) && (Hashtbl.add seen raw.at (); true)) raws

let place keys key =
  let rec go lo hi = let mid = (lo + hi) / 2 in match String.compare key keys.(mid) with 0 -> mid | c when c < 0 -> go lo mid | _ -> go (mid + 1) hi in
  go 0 (Array.length keys)

let all_of found l = let some = List.filter_map found l in if List.compare_lengths some l = 0 then Some some else None

(* the keys of each in their order, and those of all of them *)
let keys_of leading asking =
  let in_order = function ([] | [ _ ]) as keys -> keys | keys -> List.sort_uniq String.compare keys in
  let wanted = List.map (function [] -> None | values -> Option.map in_order (all_of leading.key values)) asking in
  (wanted, List.concat_map (Option.value ~default:[]) wanted)

(* What there is for these keys, or for the first of them. *)
let found_for t leading asking keys =
  (* there is so much for this one that another way can be better for it *)
  let goes_on at =
    let is_it v = leading.key v = Some keys.(at) in
    match Option.bind (List.find_map (List.find_opt is_it) asking) t.leading with Some its -> its.entries = leading.entries | None -> false
  in
  let found = if keys = [||] then [||] else t.find leading ~goes_on keys in
  let all = Array.length found and bytes = Array.fold_left (List.fold_left (fun n (raw : Raw.t) -> n + raw.size)) 0 found in
  if all > 0 then t.each <- 1 + (bytes / all);
  if all > 0 || keys = [||] then t.at_once <- Int.max 1 (Int.min (Int.min most (2 * t.at_once)) (most_bytes / t.each)) else t.begun <- Some None;
  if leading.several then Array.map once found else found

(* It is chosen by a value that somebody has, and null is none. But if all look for that it can do as well. *)
let begun t asking =
  let begin_ v = t.begun <- Some (t.leading v) and has_value = function Bson.Null -> false | v -> can_be_key v in
  if Option.is_none t.begun then begin
    match List.find_map (List.find_opt has_value) asking with
    | Some v -> begin_ v
    | None -> if List.exists (List.mem Bson.Null) asking then Option.iter (fun leading -> t.begun <- Some (Some leading)) (t.leading Null)
  end;
  Option.join t.begun

let place_of known key = Hashtbl.hash key land (Array.length known.asked - 1)

let found_before known key = let at = place_of known key in if String.equal known.asked.(at) key then known.found.(at) else None

let keep known key raws =
  let at = place_of known key in
  if not (String.equal known.asked.(at) key) then (known.asked.(at) <- key; known.found.(at) <- None)
  else (known.found.(at) <- Some raws; known.room <- known.room - 1 - List.length raws)

let find_raws t asking =
  match begun t asking with
  | None -> List.map (Fun.const None) asking
  | Some leading ->
    let wanted, all = keys_of leading asking in
    let sorted = List.sort_uniq String.compare all in
    let keys = Array.of_list sorted in
    if t.known.room <= 0 then
      t.known <- (if List.compare_lengths sorted all < 0 then { asked = Array.make 256 ""; found = Array.make 256 None; room = most_known } else nothing);
    let is_kept = t.known != nothing in
    let its = if is_kept then Array.map (found_before t.known) keys else Array.make (Array.length keys) None in
    let others = Array.of_list (List.filter (fun at -> Option.is_none its.(at)) (List.init (Array.length keys) Fun.id)) in
    let found = found_for t leading asking (Array.map (Array.get keys) others) in
    Array.iteri (fun n raws -> its.(others.(n)) <- Some raws; if is_kept then keep t.known keys.(others.(n)) raws) found;
    let found key = its.(place keys key) in
    List.map (function None -> None | Some [ key ] -> found key | Some keys -> Option.map (fun all -> once (List.concat all)) (all_of found keys)) wanted

(* what more than one looks for is decoded once *)
let find t asking =
  match begun t asking with
  | None -> List.map (Fun.const None) asking
  | Some leading ->
    let wanted, all = keys_of leading asking in
    let keys = Array.of_list (List.sort_uniq String.compare all) in
    let found = found_for t leading asking keys in
    let docs = Array.map (fun raws -> lazy (List.map t.decode raws)) found in
    let at places = if List.for_all (fun at -> at < Array.length found) places then Some places else None in
    let its = function [ at ] -> Lazy.force docs.(at) | places -> List.map t.decode (once (List.concat_map (fun at -> found.(at)) places)) in
    List.map (fun keys_of -> Option.map its (Option.bind keys_of (fun l -> at (List.map (place keys) l)))) wanted
