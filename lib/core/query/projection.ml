open Refused

(* in any order, and most names are as long as no other here *)
module Names = Map.Make (struct
  type t = string
  let compare a b = match Int.compare (String.length a) (String.length b) with 0 -> String.compare a b | c -> c
end)

type node =
  | Keep
  | Drop
  | Compute of (Bson.t -> Bson.t)  (* from the whole document *)
  | Tree of tree

(* [turns]: the names as they came, the last first. [computes]: a field is made, and so can appear where there was none. *)
and tree = { nodes : node Names.t; turns : string list; size : int; computes : bool }

(* what becomes of an array once the fields are chosen *)
type cut = Slice of { skip : int; most : int } | Matched

type t = {
  others : bool;  (* whether the fields without a node stay *)
  tree : tree;
  cuts : (string list * cut) list;
  reads : string list option;
}

let missing = Expr.missing
let computes = function Compute _ -> true | Tree t -> t.computes | Keep | Drop -> false
let empty = { nodes = Names.empty; turns = []; size = 0; computes = false }
let none = { others = true; tree = empty; cuts = []; reads = None }
let find name tree = Names.find_opt name tree.nodes
let set name node t = { t with nodes = Names.add name node t.nodes; computes = t.computes || computes node }
let add name node t = { (set name node t) with turns = name :: t.turns; size = t.size + 1 }

(* [meets] says what is to be where a path runs into another: it gets the node there, what is left of the path, and the new node *)
let rec insert ~meets t path node =
  let name = List.hd path and rest = List.tl path in
  match (find name t, rest) with
  | None, [] -> add name node t
  | None, _ -> add name (Tree (insert ~meets empty rest node)) t
  | Some (Tree sub), _ :: _ -> set name (Tree (insert ~meets sub rest node)) t
  | Some (Tree _), [] when (match node with Tree _ -> true | _ -> false) -> t
  | Some there, _ -> set name (meets there rest node) t

(* ---- find and $project: read from left to right, and the first thing that is wrong is refused, as MongoDB does ---- *)

type reading = {
  stage : bool;  (* of $project, which has neither [$elemMatch] nor [a.$], and no [$slice] of its own *)
  compute : Bson.t -> Bson.t -> Bson.t;
  mutable chosen : tree;
  mutable stay : bool option;  (* the other fields, once a field has told *)
  mutable cut : (string list * cut) list;
  mutable id : bool;  (* [_id: 1], which tells if nothing else does, *)
  mutable meta : bool;  (* and so does a [$meta] in a stage *)
  mutable element : bool;
}

let put r path node =
  let joined = String.concat "." in
  let meets _ rest _ =
    if rest = [] then refuse 31250 "Path collision at %s" (joined path)
    else refuse 31249 "Path collision at %s remaining portion %s" (joined path) (joined rest)
  in
  r.chosen <- insert ~meets r.chosen path node

let tells r stay refused = if r.stay = Some (not stay) then refused () else r.stay <- Some stay
let includes r name = tells r false (fun () -> refuse 31253 "Cannot do inclusion on field %s in exclusion projection" name)
let excludes r name = tells r true (fun () -> refuse 31254 "Cannot do exclusion on field %s in inclusion projection" name)
let has_matched r = List.exists (fun (_, cut) -> cut = Matched) r.cut

(* a double loses its fraction and a decimal is rounded; no array has more than a billion elements *)
let count (v : Bson.t) =
  let whole = match v with Decimal128 _ -> Some Decimal.(to_float (rescale `Even ~places:0 (Bson.decimal v))) | _ -> Bson.as_float v in
  Option.map (fun f -> if Float.is_nan f then 0 else int_of_float (Float.min 1e9 (Float.max (-1e9) f))) whole

let slice (v : Bson.t) =
  match v with
  | Array [ skip; most ] -> ( match (count skip, count most) with Some skip, Some most when most > 0 -> Slice { skip; most } | _ -> refuse 31272 "[skip, limit]")
  | v -> ( match count v with Some n when n < 0 -> Slice { skip = n; most = max_int } | Some most -> Slice { skip = 0; most } | None -> refuse 31273 "numbers")

let names_below before name = before @ Path.names ~most:(Path.most - List.length before) name

let matched r before name (v : Bson.t) =
  if r.stage then refuse 31324 "Cannot use positional projection in aggregation projection";
  (match v with
   | Document _ -> refuse 31271 "positional projection cannot be used with an expression or sub object"
   | Bool _ | Int _ | Int64 _ | Float _ | Decimal128 _ -> if not (Expr.truthy v) then refuse 31395 "positional projection cannot be used with exclusion"
   | _ -> refuse 31308 "positional projection cannot be used with a literal");
  if r.element then refuse 31256 "Cannot specify positional operator and $elemMatch";
  if has_matched r then refuse 31276 "Cannot specify more than one positional projection per query";
  if name = "" then refuse 5392900 "Projection on field .$ is invalid";
  let path = names_below before name in
  put r path Keep;
  includes r (name ^ ".$");
  r.cut <- (path, Matched) :: r.cut

let element r path (v : Bson.t) =
  (match v with Document _ -> () | _ -> refuse 31274 "elemMatch: Invalid argument, object required, but got %s" (Schema.type_name v));
  if has_matched r then refuse 31255 "Cannot specify positional operator and $elemMatch";
  let name = match path with [ name ] -> name | _ -> refuse 31275 "Cannot use $elemMatch projection on a nested field" in
  let test = Matcher.element v in
  let found doc =
    match Option.map (List.find_opt test) (Bson.get_list doc name) with Some (Some e) -> Bson.Array [ e ] | _ -> missing
  in
  put r path (Compute found);
  r.element <- true

(* with nothing to compute from, only what does not exist can be refused like this *)
let exists op = match Expr.compile (Document [ (op, Null) ]) with exception Refused ((168 | 31325), _) -> false | _ | (exception Refused _) -> true

let sliced r path operand =
  let cut = slice operand in
  put r path Keep;
  r.cut <- (path, cut) :: r.cut

let operator r path op operand =
  let compute () = Compute (r.compute (Document [ (op, operand) ])) in
  let expression () =
    if not (exists op) then refuse 31325 "Unknown expression %s" op;
    if r.stay = Some true then refuse 31252 "Cannot use expression other than $meta in exclusion projection";
    put r path (compute ());
    r.stay <- Some false
  in
  match op with
  | "$elemMatch" -> if r.stage then refuse 168 "Cannot use $elemMatch in this context" else element r path operand
  (* whatever speaks against the $slice of find, it may still be the expression *)
  | "$slice" when not r.stage -> ( try sliced r path operand with Refused _ -> expression ())
  | "$meta" -> put r path (compute ()); r.meta <- r.stage
  | _ -> expression ()

let rec goes_on_after_place = function "$" :: _ :: _ -> true | _ :: rest -> goes_on_after_place rest | [] -> false

let rec field r before (name, (v : Bson.t)) =
  if goes_on_after_place (List.tl (String.split_on_char '.' name)) then refuse 31394 "it's illegal to specify positional operator in the middle of a path: %s" name;
  let path () = names_below before name in
  match v with
  | _ when String.ends_with ~suffix:".$" name -> matched r before (String.sub name 0 (String.length name - 2)) v
  | Bool _ | Int _ | Int64 _ | Float _ | Decimal128 _ ->
    let path = path () and keep = Expr.truthy v in
    put r path (if keep then Keep else Drop);
    if path = [ "_id" ] then r.id <- keep else if keep then includes r name else excludes r name
  | Document [] -> refuse 51270 "Invalid empty sub-projection: %s" name
  | Document [ (op, operand) ] when Bson.is_operator_key op && not (Path.is_reference (Path.top op)) -> operator r (path ()) op operand
  | Document fields ->
    let path = path () in
    put r path (Tree empty);
    List.iter (field r path) fields
  | v ->
    let value = r.compute v in
    put r (path ()) (Compute value);
    tells r false (fun () -> refuse 31310 "Cannot use an expression %s: %s in an exclusion projection" name (Bson.to_string v))

(* What is constant is computed when all has been read, so a mistake in it is told only if there is no other. *)
let computing ?(vars = []) ?(late = false) read =
  let vars = Expr.at_one_time vars in
  let read ~late =
    let made = ref 0 in
    let compute e =
      let run = Expr.run (Expr.compile ~vars ~late e) in
      incr made;
      (* where there are many others go on in between: each may have to look for its fields in all of a large document *)
      if !made land 15 = 0 then fun doc -> Pace.now (); run doc else run
    in
    read compute
  in
  if late then read ~late else try read ~late with Refused _ as mistake -> ignore (read ~late:true); raise mistake

let read ~stage compute fields =
  let r = { stage; compute; chosen = empty; stay = None; cut = []; id = false; meta = false; element = false } in
  List.iter (field r []) fields;
  let others = match r.stay with Some stay -> stay | None -> not (r.id || r.meta || (r.element && r.cut = [])) in
  let tree = if others || find "_id" r.chosen <> None then r.chosen else add "_id" Keep r.chosen in
  let stays name = match find name tree with Some Drop -> false | _ -> true in
  let also names = List.sort_uniq String.compare (names @ List.filter stays tree.turns) in
  let reads = if others then None else Option.map also (Expr.fields (Document fields)) in
  { others; tree; cuts = List.rev r.cut; reads }

let read_all ~stage ?vars ?late fields = computing ?vars ?late (fun compute -> read ~stage compute fields)

let compile ?vars (spec : Bson.t) =
  Limits.check_asked spec;
  match spec with
  | Document [] -> none
  | Document fields -> read_all ~stage:false ?vars fields
  | _ -> refuse 14 "BSON field 'projection' is the wrong type '%s', expected type 'object'" (Schema.type_name spec)

let project ?vars ?late (spec : Bson.t) =
  match spec with
  | Document [] -> refuse 51272 "projection specification must have at least one field"
  | Document fields -> read_all ~stage:true ?vars ?late fields
  | _ -> refuse 15969 "$project specification must be an object"

let choose spec =
  let compute _ = refuse 51271 "Bad projection specification, cannot use computed fields" in
  read ~stage:true compute (Bson.fields spec)

let remove names = read_all ~stage:true (List.map (fun name -> (name, Bson.Bool false)) names)

(* ---- $addFields ------------------------------------------------------------------------------------------------ *)

(* Every value with its path. In a nested object a name with a [$] is an operator, which stands alone. Only an empty object may
   meet other paths. *)
let leaves fields =
  let seen = ref empty and found = ref [] in
  let meets _ _ _ = refuse 40176 "specification contains two conflicting paths" in
  let leaf path v =
    if v <> Bson.Document [] then seen := insert ~meets !seen path Keep;
    found := (path, v) :: !found
  in
  let rec nested path (v : Bson.t) =
    match v with
    | Document (_ :: _ as fields) when not (List.exists (fun (name, _) -> Bson.is_operator_key name) fields) ->
      List.iter
        (fun (name, v) ->
          if String.contains name '.' then refuse 40183 "cannot use dotted field name '%s' in a sub object" name;
          if name = "" then refuse 40353 "FieldPath must not end with a '.'";
          nested (path @ [ name ]) v)
        fields
    | Document (_ :: _ :: _) -> refuse 40181 "an expression specification must contain exactly one field, the name of the expression"
    | v -> leaf path v
  in
  List.iter (fun (name, v) -> nested (Path.names name) v) fields;
  List.rev !found

(* Where two paths meet the longer one counts, and of two that are the same the last one. *)
let rec longest there rest node =
  match (there, rest) with Tree _, [] -> there | _, [] -> node | _ -> Tree (insert ~meets:longest empty rest node)

let add_fields ?vars ?late (spec : Bson.t) =
  match spec with
  | Document fields ->
    let leaves = leaves fields in
    computing ?vars ?late @@ fun compute ->
    { none with tree = List.fold_left (fun tree (path, v) -> insert ~meets:longest tree path (Compute (compute v))) empty leaves }
  | _ -> refuse 40272 "$addFields specification stage must be an object, got %s" (Schema.type_name spec)

(* ---- applying -------------------------------------------------------------------------------------------------------- *)

(* What is kept stays where it was. What is made takes the place of what it replaces, or if the others go it follows what is kept.
   When all nodes have met their fields, only the others are left. *)
let rec fields others tree root kvs =
  let[@tail_mod_cons] rec go left kvs' =
    match kvs' with
    | _ when left = 0 && others -> kvs'
    | ((k, v) as field) :: rest when left > 0 -> (
      match find k tree with
      | None -> if others then field :: go left rest else go left rest
      | Some Keep -> field :: go (left - 1) rest
      | Some Drop -> go (left - 1) rest
      | Some (Compute _) when not others -> go (left - 1) rest
      | Some node -> (
        match value others node root v with
        | w when w == missing -> go (left - 1) rest
        | w -> (if w == v then field else (k, w)) :: go (left - 1) rest))
    | _ -> if tree.computes then (made [@tailcall false]) others tree root (if left = tree.size then [] else kvs) else []
  in
  go tree.size kvs

and made others tree root kvs =
  let there = Wide.of_fields kvs in
  List.filter_map
    (fun k ->
      let node = Names.find k tree.nodes in
      let wanted = match node with Compute _ when not others -> true | _ -> computes node && (match Wide.find there k with Nowhere -> true | At _ -> false) in
      if not wanted then None else match value others node root missing with v when v == missing -> None | v -> Some (k, v))
    (List.rev tree.turns)

and value others node root v =
  match node with
  | Keep -> v
  | Drop -> missing
  | Compute f -> f root
  | Tree tree -> inside others tree root v

and inside others tree root (v : Bson.t) =
  match v with
  | Document kvs -> Document (fields others tree root kvs)
  | Array l -> Array (List.filter_map (fun v -> match inside others tree root v with v when v == missing -> None | v -> Some v) l)
  | _ when tree.computes -> Document (fields others tree root [])
  | v -> if others then v else missing

let[@tail_mod_cons] rec take n = function x :: l when n > 0 -> x :: take (n - 1) l | _ -> []
let rec drop n = function _ :: l when n > 0 -> drop (n - 1) l | l -> l

(* [f] gets the first array on the path, and what is left of the path there *)
let rec array_on path f (v : Bson.t) =
  match (path, v) with
  | _, Array l -> f path l
  | name :: rest, Document kvs -> Bson.Document (List.map (fun ((k, v) as field) -> if String.equal k name then (k, array_on rest f v) else field) kvs)
  | _ -> v

let rec shorten skip most path l =
  match path with
  | [] -> Bson.Array (take most (drop (if skip < 0 then List.length l + skip else skip) l))
  | _ -> Array (List.map (function Bson.Document _ as d -> array_on path (shorten skip most) d | v -> v) l)

let only position _ l =
  match Option.map (List.nth_opt l) position with
  | Some (Some e) -> Bson.Array [ e ]
  | Some None -> refuse 51247 "positional operator '.$' element mismatch"
  | None -> refuse 51246 "positional operator '.$' couldn't find a matching element in the array"

let cut position doc (path, how) = array_on path (match how with Slice { skip; most } -> shorten skip most | Matched -> only position) doc

let apply ?position t (doc : Bson.t) =
  match doc with
  | Document kvs when t != none ->
    List.fold_left (cut position) (if t.others && Names.is_empty t.tree.nodes then doc else Document (fields t.others t.tree doc kvs)) t.cuts
  | v -> v

(* ---- several $addFields, one after the other ------------------------------------------------------------------------------ *)

(* It stands where one of them found nothing for a field, until another one sets it there or the last one is done. *)
let hole = Bson.String "nothing yet"

let rec with_holes tree =
  let node = function
    | Compute f -> Compute (fun root -> match f root with v when v == missing -> hole | v -> v)
    | Tree tree -> Tree (with_holes tree)
    | node -> node
  in
  { tree with nodes = Names.map node tree.nodes }

let rec has_hole : Bson.t -> bool = function
  | Document kvs -> List.exists (fun (_, v) -> v == hole || has_hole v) kvs
  | Array l -> List.exists has_hole l
  | _ -> false

let rec closed (v : Bson.t) : Bson.t =
  match v with
  | Document kvs when has_hole v -> Document (List.filter_map (fun (k, v) -> if v == hole then None else Some (k, closed v)) kvs)
  | Array l when has_hole v -> Array (List.map closed l)
  | v -> v

let in_turn ts =
  let names = List.concat_map (fun t -> t.tree.turns) ts in
  if List.compare_lengths (List.sort_uniq String.compare names) names = 0 then fun doc -> List.fold_left (fun doc t -> apply t doc) doc ts
  else
    let set doc tree = Bson.Document (fields true tree (closed doc) (Bson.fields doc)) in
    let trees = List.map (fun t -> with_holes t.tree) ts in
    fun doc -> closed (List.fold_left set doc trees)

let positional t = List.exists (fun (_, cut) -> cut = Matched) t.cuts

let fields t = t.reads
let picks t = (not t.others) && t.cuts = [] && Names.for_all (fun _ -> function Keep | Drop -> true | Compute _ | Tree _ -> false) t.tree.nodes
let shows t name = match find name t.tree with None -> t.others | Some Drop -> false | Some _ -> true
let keeps t name = match find name t.tree with None -> t.others | Some Keep -> true | Some _ -> false
