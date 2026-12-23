open Query

type source = Records | Entries of Catalog.index
type run = Scan.run = { prefix : int; ranges : Store.range list }
type scan = { source : source; runs : run list; backwards : bool }
type t = { scans : scan list; sorted : bool; exact : bool; whole : bool }

(* ---- the values a condition allows ---------------------------------------------------------------

   As ranges of encoded values, sorted and apart. A value that is one point is its encoding up to the successor of that,
   and since no encoding begins another there is nothing else in between. *)

let point e : Store.range = { lo = e; hi = Index.successor e }
let is_point (r : Store.range) = r.hi <> None && r.hi = Index.successor r.lo
let before a b = match (a, b) with _, None -> true | None, _ -> false | Some a, Some b -> String.compare a b <= 0
let least a b = if before a b then a else b
let not_empty (r : Store.range) = match r.hi with None -> true | Some hi -> String.compare r.lo hi < 0

let union (ranges : Store.range list) =
  let rec join : Store.range list -> _ = function
    | a :: b :: rest when before (Some b.lo) a.hi && a.hi <> Some b.lo -> join ({ a with hi = (if before a.hi b.hi then b.hi else a.hi) } :: rest)
    | a :: rest -> a :: join rest
    | [] -> []
  in
  let in_order (a : Store.range) (b : Store.range) =
    match String.compare a.lo b.lo with 0 -> if a.hi = b.hi then 0 else if before a.hi b.hi then -1 else 1 | c -> c
  in
  join (List.sort_uniq in_order ranges)

let intersect a b =
  List.concat_map
    (fun (x : Store.range) ->
      List.filter not_empty (List.map (fun (y : Store.range) : Store.range -> { lo = max x.lo y.lo; hi = least x.hi y.hi }) b))
    a

let rank v = Bson.type_rank v
let min_rank = rank Min_key
let array_rank = rank (Array [])
let max_rank = rank Max_key

(* [None] if an index cannot say, or only of single elements: a condition on a whole array is one *)
let rec allowed (c : Matcher.condition) =
  let compared v ~below ~with_it =
    let rank = rank v and e = Key_codec.encode v in
    if rank = array_rank || rank = min_rank || rank = max_rank then None
    else if e = Key_codec.nan || rank = 1 then Some (if with_it then [ point e ] else [])
    else
      let bracket = Key_codec.bracket rank in
      (* NaN is the first of the numbers and in no range of them *)
      let first = if rank = 2 then Option.get (Index.successor Key_codec.nan) else bracket in
      let after = Index.successor e in
      let range : Store.range =
        if below then { lo = first; hi = (if with_it then after else Some e) }
        else { lo = (if with_it then e else Option.get after); hi = Index.successor bracket }
      in
      Some (if not_empty range then [ range ] else [])
  in
  match c with
  | Eq (Array _) -> None
  | Eq v -> Some [ point (Key_codec.encode v) ]
  | Lt v -> compared v ~below:true ~with_it:false
  | Lte v -> compared v ~below:true ~with_it:true
  | Gt v -> compared v ~below:false ~with_it:false
  | Gte v -> compared v ~below:false ~with_it:true
  | In (vs, patterns) ->
    let ranges = List.map allowed (List.map (fun v -> Matcher.Eq v) (Array.to_list vs) @ List.map (fun p -> Matcher.Regex p) patterns) in
    if List.for_all Option.is_some ranges then Some (union (List.concat_map Option.get ranges)) else None
  | Regex p ->
    Option.map
      (fun prefix ->
        let pattern, options = Pattern.source p in
        let e = Key_codec.encode (String prefix) in
        let e = String.sub e 0 (String.length e - 2) in
        (* not a point: many values begin like this *)
        [ { (point e) with lo = e ^ "\000" }; point (Key_codec.encode (Regex { pattern; options })) ])
      (Pattern.prefix p)
  | Never -> Some []
  | Exists | Type _ | Size _ | Mod _ | Bits _ | Not _ | Element _ | Place _ -> None

let says_all : Matcher.condition -> bool = function Eq _ | Lt _ | Lte _ | Gt _ | Gte _ | In (_, []) | Never -> true | _ -> false

let null = Key_codec.encode Null
let holds_null ranges = List.exists (fun (r : Store.range) -> String.compare r.lo null <= 0 && not (before r.hi (Some null))) ranges
let present c = match (c : Matcher.condition) with Exists -> true | c -> ( match allowed c with Some r -> not (holds_null r) | None -> false)

(* the conditions that all have to hold, by field *)
let rec conjuncts (node : Matcher.node) = match node with And l -> List.concat_map conjuncts l | n -> [ n ]
let on name nodes = List.filter_map (function Matcher.Field (n, c) when n = name -> Some c | _ -> None) nodes

(* whether a document that matches is sure to be in a partial index *)
let implied nodes (filter : Matcher.t) =
  let within a b = match (allowed a, allowed b) with Some a, Some b -> union (intersect a b) = a | _ -> false in
  let holds : Matcher.node -> bool = function
    | Field (name, Exists) -> List.exists present (on name nodes)
    | Field (name, c) ->
      List.exists (fun given -> within given c || match given with Matcher.Eq v when v <> Null -> Matcher.holds [ c ] v | _ -> false) (on name nodes)
    | _ -> false
  in
  List.for_all holds (conjuncts (Matcher.node filter))

(* ---- one index --------------------------------------------------------------------------------------- *)

type constraints = Points of string list | Ranges of Store.range list | Free

(* Each element of an array has an entry of its own, so two conditions can be met by two entries: only one of them may
   narrow the search. *)
let constrain ~multikey name nodes =
  let numbered () = List.exists (fun part -> int_of_string_opt part <> None) (List.tl (String.split_on_char '.' name)) in
  (* [a.0] is missing in an element of [a] too, for which there is no entry *)
  let sure ranges = not (holds_null ranges && numbered ()) in
  match List.filter sure (List.filter_map allowed (on name nodes)) with
  | [] -> Free
  | first :: more ->
    let size l = List.fold_left (fun n r -> n + if is_point r then 1 else 1000) 0 l in
    let ranges =
      if multikey then List.fold_left (fun a b -> if size b < size a then b else a) first more else union (List.fold_left intersect first more)
    in
    if List.for_all is_point ranges then Points (List.map (fun (r : Store.range) -> r.lo) ranges) else Ranges ranges

(* the same values in an index that has them the other way round *)
let turn (r : Store.range) : Store.range =
  { lo = (match r.hi with None -> "" | Some hi -> Option.value ~default:"" (Index.successor (Key_codec.complement hi)));
    hi = Index.successor (Key_codec.complement r.lo) }

(* A point of the turned order is still one: what begins with the complement. *)
let turn_point e = Key_codec.complement e

type candidate = {
  scan : scan;
  fixed : (string * bool) list;  (** the leading fields with nothing but points, and whether that is one *)
  bounded : int;  (** how many fields narrow the search *)
  certain : bool;  (** unique, and all its fields known *)
  complete : bool;  (** the ranges say all that the selector does *)
}

let most_points = 200

(* of a key that is too long only the beginning is kept, so a bound can say no more than that *)
let bound most (r : Store.range) : Store.range =
  { lo = (if String.length r.lo > most then String.sub r.lo 0 most else r.lo);
    hi = (match r.hi with Some h when String.length h > most -> Index.successor (String.sub h 0 most) | h -> h) }

let candidate nodes ~source ~multikey ~cut ~unique (fields : Key.field list) =
  let seen = ref [] in
  let conditions (f : Key.field) =
    let top = f.path.name in
    (* two fields inside of one array: an entry has them of the same element, and the selector need not *)
    if multikey && List.mem top !seen then Free
    else begin
      let c = constrain ~multikey f.name nodes in
      if c <> Free then seen := top :: !seen;
      c
    end
  in
  let whole prefix : Store.range = { lo = prefix; hi = Index.successor prefix } in
  let rec go prefixes fixed n (fields : Key.field list) =
    let stop ?(n = n) runs = (runs, List.rev fixed, n, false) in
    match fields with
    | [] -> (List.map (fun p -> { prefix = String.length p; ranges = [ whole p ] }) prefixes, List.rev fixed, n, true)
    | f :: rest -> (
      match conditions f with
      | Free -> stop (List.map (fun p -> { prefix = String.length p; ranges = [ whole p ] }) prefixes)
      | Points l when List.length l * List.length prefixes <= most_points || n = 0 ->
        let l = if f.down then List.rev_map turn_point l else l in
        go (List.concat_map (fun p -> List.map (fun e -> p ^ e) l) prefixes) ((f.name, List.compare_length_with l 1 = 0) :: fixed) (n + 1) rest
      | Points l -> ranged prefixes fixed n f (List.map point l)
      | Ranges l -> ranged prefixes fixed n f l)
  and ranged prefixes fixed n f l =
    let l = if f.down then List.rev_map turn l else l in
    let runs =
      List.map
        (fun p ->
          { prefix = String.length p;
            ranges = List.map (fun (r : Store.range) : Store.range -> { lo = p ^ r.lo; hi = (match r.hi with Some h -> Some (p ^ h) | None -> Index.successor p) }) l })
        prefixes
    in
    (runs, List.rev fixed, n + 1, false)
  in
  let runs, fixed, bounded, all = go [ "" ] [] 0 fields in
  let most = (match source with Records -> Index.longest_id | Entries _ -> Index.longest) - Index.hash in
  let runs' = List.map (fun r -> { r with ranges = List.map (bound most) r.ranges }) runs in
  let cut = cut || runs' <> runs in
  let runs = runs' in
  let narrowed = List.filteri (fun i _ -> i < bounded) fields in
  let complete =
    (not multikey) && (not cut)
    && List.for_all
         (function Matcher.Field (name, c) -> says_all c && allowed c <> None && List.exists (fun (f : Key.field) -> f.name = name) narrowed | And [] -> true | _ -> false)
         nodes
  in
  { scan = { source; runs; backwards = false }; fixed; bounded; certain = unique && all && fixed <> []; complete }

let id_field : Key.field = { name = "_id"; path = Path.parse "_id"; down = false }

(* ---- the order ----------------------------------------------------------------------------------------------

   The entries of an index come in the order of its fields and then of the ids. A field that is known to have one value
   takes no part. If the search has several points for the leading fields, the entries behind each are in the order of the
   fields that follow, and merging them keeps it. *)

let in_order ~fields ~fixed ~merged sort =
  let one name = List.assoc_opt name fixed = Some true in
  let passed name = one name || (merged && List.mem_assoc name fixed) in
  let rec follow turned sort fields =
    match (sort, fields) with
    | [], _ -> Some (turned = Some true)
    | (name, _) :: sort, _ when one name -> follow turned sort fields
    | (name, dir) :: sort', (f, down) :: fields' ->
      if name = f && (not (merged && List.mem_assoc f fixed)) && (turned = None || turned = Some (down <> (dir < 0))) then follow (Some (down <> (dir < 0))) sort' fields'
      else if passed f then follow turned sort fields'
      else None
    | _ :: _, [] -> None
  in
  follow None sort fields

let ordered ~by_id ~multikey ~cut ~fields sort c =
  let fields = List.map (fun (f : Key.field) -> (f.name, f.down)) fields in
  let fields = if List.mem_assoc "_id" fields || not by_id then fields else fields @ [ ("_id", false) ] in
  let turn_round scan = { scan with backwards = true; runs = List.rev_map (fun r -> { r with ranges = List.rev r.ranges }) scan.runs } in
  let result merged = function
    | None -> None
    | Some backwards ->
      let scan = if merged then c.scan else { c.scan with runs = [ { prefix = 0; ranges = List.concat_map (fun r -> r.ranges) c.scan.runs } ] } in
      Some { c with scan = (if backwards then turn_round scan else scan) }
  in
  if multikey || cut || sort = [] then None
  else
    match result false (in_order ~fields ~fixed:c.fixed ~merged:false sort) with
    | Some _ as r -> r
    | None -> result true (in_order ~fields ~fixed:c.fixed ~merged:true sort)

(* runs that need not be merged are one *)
let flat c = { c with scan = { c.scan with runs = [ { prefix = 0; ranges = List.concat_map (fun r -> r.ranges) c.scan.runs } ] } }

(* ---- choosing --------------------------------------------------------------------------------------------------- *)

let everything = { source = Records; runs = [ { prefix = 0; ranges = [ Store.everything ] } ]; backwards = false }

let usable nodes (i : Catalog.index) =
  i.ready
  && (match i.spec.kind with Ordered | Hashed -> true | Sphere | Plane | Wildcard -> false)
  && ((not i.spec.sparse) || List.exists (fun (f : Key.field) -> List.exists present (on f.name nodes)) i.spec.fields)
  && match i.spec.partial with None -> true | Some (_, m) -> implied nodes m

let rec search (c : Catalog.collection) nodes sort ~by_id ~limited ~count =
  let of_records () = (candidate nodes ~source:Records ~multikey:false ~cut:c.long_ids ~unique:true [ id_field ], false, c.long_ids, [ id_field ]) in
  let of_index (i : Catalog.index) =
    (candidate nodes ~source:(Entries i) ~multikey:i.multikey ~cut:i.cut ~unique:(Place.unique i.spec) i.spec.fields, i.multikey, i.cut || c.long_ids, i.spec.fields)
  in
  let of_indexes () = List.map of_index (List.filter (usable nodes) c.indexes) in
  let all =
    if not by_id then of_indexes () else match of_records () with ({ certain = true; _ }, _, _, _) as it -> [ it ] | it -> it :: of_indexes ()
  in
  let in_order (c, multikey, cut, fields) = ordered ~by_id ~multikey ~cut ~fields sort c in
  let plan ?(sorted = false) c = Some { scans = [ c.scan ]; sorted; exact = c.complete; whole = c.bounded = 0 } in
  let bounded = List.filter (fun (c, _, _, _) -> c.bounded > 0) all in
  let more a b = if b.bounded > a.bounded then b else a in
  let best = function [] -> None | c :: l -> Some (List.fold_left more c l) in
  match List.find_opt (fun (c, _, _, _) -> c.certain) bounded with
  | Some (c, _, _, _) -> plan (flat c)
  | None -> (
    match best (List.filter_map in_order bounded) with
    | Some c when limited || List.compare_length_with bounded 1 = 0 -> plan ~sorted:true c
    | served -> (
      let unbounded = if sort = [] then None else List.find_map in_order all in
      match (List.map (fun (c, _, _, _) -> flat c) bounded, unbounded) with
      | [], _ -> (
        match (branches c nodes ~by_id ~count, unbounded) with
        | Some scans, _ -> Some { scans; sorted = false; exact = false; whole = false }
        | None, Some c -> plan ~sorted:true c
        | None, None -> None)
      | [ only ], None -> plan only
      | several, _ ->
        (* the fewest entries win; counting goes on only until one of them has no more *)
        let rec race most =
          let counted = List.map (fun c -> (count c.scan ~most, c)) several in
          let n, c = List.fold_left (fun (n, c) (m, d) -> if m < n || (m = n && d.bounded > c.bounded) then (m, d) else (n, c)) (List.hd counted) (List.tl counted) in
          if n < most || most >= 10_000 then (n, c) else race (most * 10)
        in
        let n, c = race 100 in
        (match (served, unbounded) with
         | Some s, _ when s.bounded >= c.bounded -> plan ~sorted:true s
         | _, Some u when limited && n >= 10_000 -> plan ~sorted:true u
         | _ -> plan c)))

(* an [$or] of which every branch has an index *)
and branches c nodes ~by_id ~count =
  let each branch =
    match search c (conjuncts branch) [] ~by_id ~limited:false ~count with Some { scans; whole = false; _ } -> Some scans | _ -> None
  in
  List.find_map
    (function
      | Matcher.Or l ->
        let found = List.map each l in
        if List.for_all Option.is_some found then Some (List.concat_map Option.get found) else None
      | _ -> None)
    nodes

(* the bytes of a point that was not cut are the key itself *)
let whole_id = Index.longest_id - Index.hash

let is_id (r : Store.range) = String.length r.lo < whole_id && is_point r
let one_id = function { source = Records; runs = [ { ranges = [ r ]; _ } ]; _ } when is_id r -> Some r.lo | _ -> None
let single r = if is_id r then { r with hi = Some (r.lo ^ "\000") } else r

(* the most frequent query of all, which needs no thought *)
let with_id v =
  let key = Key_codec.encode v in
  if String.length key >= whole_id then None
  else Some { scans = [ { source = Records; runs = [ { prefix = 0; ranges = [ point key ] } ]; backwards = false } ]; sorted = true; exact = true; whole = false }

let choose c selector order ~by_id ~limited ~count =
  let nodes = conjuncts (Matcher.node selector) in
  let sort = Sorter.fields order in
  let search nodes = search c nodes sort ~by_id ~limited ~count in
  let plan =
    match nodes with
    | _ when Sorter.natural order -> None
    | [ Field ("_id", Eq ((Object_id _ | String _ | Int _) as v)) ] when by_id -> ( match with_id v with None -> search nodes | plan -> plan)
    | [] -> if sort = [] then None else search []
    | _ -> search nodes
  in
  match plan with
  | Some p -> { p with whole = p.whole && nodes <> [] }
  | None -> { scans = [ { everything with backwards = Sorter.backwards order } ]; sorted = sort = []; exact = nodes = []; whole = nodes <> [] }

let explain t : Bson.t =
  let stage scan : Bson.t =
    let direction : Bson.t = String (if scan.backwards then "backward" else "forward") in
    match scan.source with
    | Records when scan.runs = everything.runs -> Document [ ("stage", String "COLLSCAN"); ("direction", direction) ]
    | Records -> Document [ ("stage", String "IDHACK") ]
    | Entries i ->
      Document [ ("stage", String "IXSCAN"); ("keyPattern", i.spec.keys); ("indexName", String i.spec.name); ("isMultiKey", Bool i.multikey); ("direction", direction) ]
  in
  match t.scans with [ s ] -> stage s | l -> Document [ ("stage", String "OR"); ("inputStages", Array (List.map stage l)) ]
