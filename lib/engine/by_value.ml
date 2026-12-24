open Query

(* How values lead to documents. [key] is where one leads to, if its entries say all about who has it, and [several]: more than one of them can be of the same document. *)
type leading = { plan : Way.plan; entries : Store.db option; key : Bson.t -> string option; several : bool }

type t = {
  leading : Bson.t -> leading option;
  find : leading -> goes_on:(int -> bool) -> string array -> Raw.t list array;
  decode : Raw.t -> Bson.t;
  mutable begun : leading option option;  (* not before somebody asks *)
  mutable at_once : int;
}

(* What was found is held until all that have asked have got theirs. The values made of so much have died before OCaml's collector comes for them, and more at once would
   take no less time for each. *)
let most_bytes = 1 lsl 17
let most = 256

(* null is in the entries of documents without the field too, an array can be there by its elements, and a pattern asks for what matches it *)
let has_entries : Bson.t -> bool = function Null | Array _ | Regex _ -> false | _ -> true

let leading (w : _ Catalog.work) (c : Catalog.collection) ?collation ~is_exact (plan : Way.plan) v =
  let from source ~collation:its ~entries ~several encode =
    let whole = Index.whole source and alike = Collation.same its collation in
    let key v =
      if has_entries v && (alike || not (Collation.has_text v)) then let key = encode v in if String.length key <= whole then Some key else None else None
    in
    Some { plan; entries; key; several }
  in
  match plan with
  | { scans = [ { source; runs = [ { ranges = [ (range, _) ]; _ } ]; values = []; backwards = false; turns = 0; _ } ]; each = 0; instead = None; exact; _ } when exact || not is_exact ->
    let found =
      match source with
      | Records -> from source ~collation:c.collation ~entries:None ~several:false (Index.id ?collation:c.collation)
      (* two values can have the same hash, and nobody would look at them again *)
      | Entries ({ spec = { kind = Ordered | Hashed; partial = None; wildcard = None; _ }; of_rows = false; _ } as i) when exact || i.spec.kind = Ordered ->
        let several = List.exists (( <> ) 0) i.arrays in
        from source ~collation:i.spec.collation ~entries:(Some (Catalog.to_read w i)) ~several (fun v -> Key.key i.spec [ v ])
      | Entries _ -> None
    in
    (* and is about nothing else than this value *)
    Option.bind found (fun found -> match found.key v with Some key when Plan.point key = range -> Some found | _ -> None)
  | _ -> None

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
  { leading = (fun v -> leading w c ?collation ~is_exact:(Option.is_none meets) (plan v) v); find; decode = Raw.decode ?only; begun = None; at_once = 1 }

let at_once t = t.at_once

(* each document the first time that it comes up; it lies where it lies *)
let once raws =
  let seen = Hashtbl.create 16 in
  List.filter (fun (raw : Raw.t) -> (not (Hashtbl.mem seen raw.at)) && (Hashtbl.add seen raw.at (); true)) raws

let place keys key =
  let rec go lo hi = let mid = (lo + hi) / 2 in match String.compare key keys.(mid) with 0 -> mid | c when c < 0 -> go lo mid | _ -> go (mid + 1) hi in
  go 0 (Array.length keys)

let all_of found l = let some = List.filter_map found l in if List.compare_lengths some l = 0 then Some some else None

let found_for t leading asking =
  let wanted = List.map (function [] -> None | values -> all_of leading.key values) asking in
  let keys = Array.of_list (List.sort_uniq String.compare (List.concat_map (Option.value ~default:[]) wanted)) in
  if keys = [||] then List.map (Fun.const None) asking
  else begin
    (* there is so much for this one that another way can be better for it *)
    let goes_on at =
      let is_it v = leading.key v = Some keys.(at) in
      match Option.bind (List.find_map (List.find_opt is_it) asking) t.leading with Some its -> its.entries = leading.entries | None -> false
    in
    let found = t.find leading ~goes_on keys in
    let all = Array.length found and bytes = Array.fold_left (List.fold_left (fun n (raw : Raw.t) -> n + raw.size)) 0 found in
    if all = 0 then t.begun <- Some None else t.at_once <- Int.max 1 (Int.min (Int.min most (2 * t.at_once)) (most_bytes / (1 + (bytes / all))));
    let found = if leading.several then Array.map once found else found in
    let docs = Array.map (fun raws -> lazy (List.map t.decode raws)) found in
    let of_ = function
      | [ key ] -> let at = place keys key in if at < all then Some (Lazy.force docs.(at)) else None
      | several ->
        let places = List.sort_uniq Int.compare (List.map (place keys) several) in
        if List.for_all (fun at -> at < all) places then Some (List.map t.decode (once (List.concat_map (fun at -> found.(at)) places))) else None
    in
    List.map (fun keys -> Option.bind keys of_) wanted
  end

let find t asking =
  if Option.is_none t.begun then Option.iter (fun values -> t.begun <- Some (t.leading (List.find has_entries values))) (List.find_opt (List.exists has_entries) asking);
  match t.begun with Some (Some leading) -> found_for t leading asking | _ -> List.map (Fun.const None) asking
