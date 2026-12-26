open Refused

(* in any order, and most names are as long as no other here *)
module Names = Map.Make (struct
  type t = string
  let compare a b = match Int.compare (String.length a) (String.length b) with 0 -> String.compare a b | c -> c
end)

(* C reads all of this as well, in shown.c. *)
type node =
  | Keep
  | Drop
  | Compute of { run : Bson.t -> Bson.t; expr : Expr.t }  (* from the whole document *)
  | Tree of tree
  | First of { inner : Selector.inner; found : Bson.t -> Bson.t }  (* the first element that meets this, likewise from the whole *)

(* The [nodes] are as they came, with a [table] if they are many. [computes]: a field is made, and so can appear where there was none. *)
and tree = { nodes : (string * node) list; size : int; table : (string, node) Hashtbl.t option; computes : bool }

(* what becomes of an array once the fields are chosen *)
type cut = Slice of { skip : int; most : int } | Matched

type t = {
  others : bool;  (* whether the fields without a node stay *)
  tree : tree;
  cuts : (string list * cut) list;
  reads : string list option;
}

let missing = Expr.missing
let computes = function Compute _ | First _ -> true | Tree t -> t.computes | Keep | Drop -> false

let of_nodes nodes =
  let size = List.length nodes in
  let table () = let all = Hashtbl.create size in List.iter (fun (name, node) -> Hashtbl.add all name node) nodes; all in
  { nodes; size; table = (if size > Wide.narrow then Some (table ()) else None); computes = List.exists (fun (_, n) -> computes n) nodes }

let empty = of_nodes []
let none = { others = true; tree = empty; cuts = []; reads = None }
let rec search name = function [] -> None | (k, n) :: rest -> if Bson.same_name k name then Some n else search name rest
let find name tree = match tree.table with None -> search name tree.nodes | Some table -> Hashtbl.find_opt table name

(* While it is read: what is at each name, and the names as they came, the last first. *)
type growing = { at : growth Names.t; names : string list }
and growth = Leaf of node | Fork of growing

let seed = { at = Names.empty; names = [] }

(* [meets] says what is to be where a path runs into another: it gets what is there, what is left of the path, and what comes *)
let rec insert ~meets t path growth =
  let name = List.hd path and rest = List.tl path in
  let put growth = { at = Names.add name growth t.at; names = if Names.mem name t.at then t.names else name :: t.names } in
  match (Names.find_opt name t.at, rest) with
  | None, [] -> put growth
  | None, _ -> put (Fork (insert ~meets seed rest growth))
  | Some (Fork inner), _ :: _ -> put (Fork (insert ~meets inner rest growth))
  | Some (Fork _), [] when (match growth with Fork _ -> true | Leaf _ -> false) -> t
  | Some there, _ -> put (meets there rest growth)

let rec grown t = of_nodes (List.rev_map (fun name -> (name, match Names.find name t.at with Leaf node -> node | Fork inner -> Tree (grown inner))) t.names)

(* ---- find and $project: read from left to right, and the first thing that is wrong is refused, as MongoDB does ---- *)

type reading = {
  stage : bool;  (* of $project, which has neither [$elemMatch] nor [a.$], and no [$slice] of its own *)
  compute : Bson.t -> node;
  known : Vocabulary.expressions;
  collation : Collation.t option;
  mutable chosen : growing;
  mutable stay : bool option;  (* the other fields, once a field has told *)
  mutable cut : (string list * cut) list;
  mutable id : bool;  (* [_id: 1], which tells if nothing else does, *)
  mutable meta : bool;  (* and so does a [$meta] in a stage *)
  mutable element : bool;
}

let put r path growth =
  let joined = String.concat "." in
  let meets _ rest _ =
    if rest = [] then refuse 31250 "Path collision at %s" (joined path)
    else refuse 31249 "Path collision at %s remaining portion %s" (joined path) (joined rest)
  in
  r.chosen <- insert ~meets r.chosen path growth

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
  put r path (Leaf Keep);
  includes r (name ^ ".$");
  r.cut <- (path, Matched) :: r.cut

let element r path (v : Bson.t) =
  (match v with Document _ -> () | _ -> refuse 31274 "elemMatch: Invalid argument, object required, but got %s" (Schema.type_name v));
  if has_matched r then refuse 31255 "Cannot specify positional operator and $elemMatch";
  let name = match path with [ name ] -> name | _ -> refuse 31275 "Cannot use $elemMatch projection on a nested field" in
  let inner, test = Matcher.element ?collation:r.collation v in
  let found doc =
    match Option.map (List.find_opt test) (Bson.get_list doc name) with Some (Some e) -> Bson.Array [ e ] | _ -> missing
  in
  put r path (Leaf (First { inner; found }));
  r.element <- true

(* with nothing to compute from, only what does not exist can be refused like this *)
let exists r op = match r.known.compile ~vars:Vars.none ~late:false (Document [ (op, Null) ]) with exception Refused ((168 | 31325), _) -> false | _ | (exception Refused _) -> true

let sliced r path operand =
  let cut = slice operand in
  put r path (Leaf Keep);
  r.cut <- (path, cut) :: r.cut

let operator r path op operand =
  let compute () = r.compute (Document [ (op, operand) ]) in
  let expression () =
    if not (exists r op) then refuse 31325 "Unknown expression %s" op;
    if r.stay = Some true then refuse 31252 "Cannot use expression other than $meta in exclusion projection";
    put r path (Leaf (compute ()));
    r.stay <- Some false
  in
  match op with
  | "$elemMatch" -> if r.stage then refuse 168 "Cannot use $elemMatch in this context" else element r path operand
  (* whatever speaks against the $slice of find, it may still be the expression *)
  | "$slice" when not r.stage -> ( try sliced r path operand with Refused _ -> expression ())
  | "$meta" -> put r path (Leaf (compute ())); r.meta <- r.stage
  | _ -> expression ()

let rec goes_on_after_place = function "$" :: _ :: _ -> true | _ :: rest -> goes_on_after_place rest | [] -> false

let rec field r before (name, (v : Bson.t)) =
  Pace.step ();
  if goes_on_after_place (List.tl (String.split_on_char '.' name)) then refuse 31394 "it's illegal to specify positional operator in the middle of a path: %s" name;
  let path () = names_below before name in
  match v with
  | _ when String.ends_with ~suffix:".$" name -> matched r before (String.sub name 0 (String.length name - 2)) v
  | Bool _ | Int _ | Int64 _ | Float _ | Decimal128 _ ->
    let path = path () and keep = Expr.truthy v in
    put r path (Leaf (if keep then Keep else Drop));
    if path = [ "_id" ] then r.id <- keep else if keep then includes r name else excludes r name
  | Document [] -> refuse 51270 "Invalid empty sub-projection: %s" name
  | Document [ (op, operand) ] when Bson.is_operator_key op && not (Path.is_reference (Path.top op)) -> operator r (path ()) op operand
  | Document fields ->
    let path = path () in
    put r path (Fork seed);
    List.iter (field r path) fields
  | v ->
    let value = r.compute v in
    put r (path ()) (Leaf value);
    tells r false (fun () -> refuse 31310 "Cannot use an expression %s: %s in an exclusion projection" name (Bson.to_string v))

(* A mistake in a stage is told with its name. What is constant is computed when all has been read, so a mistake in that is told only if there is no other. *)
let computing ?stage ~(known : Vocabulary.expressions) ~vars ?(late = false) read =
  let vars = Expr.at_one_time vars in
  let read ~late =
    let made = ref 0 in
    let compute e =
      let expr = known.compile ~vars ~late e in
      let run = Expr.run expr in
      incr made;
      Pace.at !made;
      (* where there are many others go on in between: each may have to look for its fields in all of a large document *)
      Compute { run = (if !made land 15 = 0 then fun doc -> Pace.now (); run doc else run); expr }
    in
    read compute
  in
  let checked () =
    (* that something is not known of the documents is found out by who looks at all stages *)
    try read ~late:true with
    | Refused (code, why) as mistake -> (
      match stage with Some name when code <> 40218 -> refuse code "Invalid %s :: caused by :: %s" name why | _ -> raise mistake)
  in
  if late then checked () else try read ~late with Refused _ as mistake -> ignore (checked ()); raise mistake

(* the paths of all that is kept or made *)
let rec paths_in tree =
  let paths = function
    | _, Drop -> []
    | name, Tree sub -> ( match paths_in sub with [] -> [ name ] | paths -> List.map (fun path -> name ^ "." ^ path) paths)
    | name, (Keep | Compute _ | First _) -> [ name ]
  in
  List.concat_map paths tree.nodes

let read ~stage ?collation ~(known : Vocabulary.expressions) compute fields =
  if stage && fields = [] then refuse 51272 "projection specification must have at least one field";
  let r = { stage; compute; known; collation; chosen = seed; stay = None; cut = []; id = false; meta = false; element = false } in
  List.iter (field r []) fields;
  let others = match r.stay with Some stay -> stay | None -> not (r.id || r.meta || (r.element && r.cut = [])) in
  let chosen = grown r.chosen in
  let tree =
    if others then chosen
    else if find "_id" chosen = None then of_nodes (("_id", Keep) :: chosen.nodes)
    else of_nodes (List.filter (function _, Drop -> false | _ -> true) chosen.nodes)
  in
  let reads = if others then None else Option.map (List.append (paths_in tree)) (known.paths (Document fields)) in
  { others; tree; cuts = List.rev r.cut; reads }

let read_all ?stage ~known ?(vars = Vars.none) ?late fields =
  computing ?stage ~known ~vars ?late (fun compute -> read ~stage:(stage <> None) ?collation:vars.collation ~known compute fields)

let of_find ~known ?vars (spec : Bson.t) =
  match spec with
  | Document [] -> none
  | Document fields -> Limits.check_asked spec; read_all ~known ?vars fields
  | _ -> refuse 14 "BSON field 'projection' is the wrong type '%s', expected type 'object'" (Schema.type_name spec)

let compile ?vars spec = Vocabulary.whole (); of_find ~known:Vocabulary.all ?vars spec
let plain ?vars spec = of_find ~known:Vocabulary.known ?vars spec

let project ?vars ?late (spec : Bson.t) =
  match spec with
  | Document fields -> read_all ~stage:"$project" ~known:Vocabulary.all ?vars ?late fields
  | _ -> refuse 15969 "$project specification must be an object"

let choose spec =
  let compute _ = refuse 51271 "Bad projection specification, cannot use computed fields when parsing a spec in kBanComputedFields mode" in
  read ~stage:true ~known:Vocabulary.all compute (Bson.fields spec)

let remove names = read_all ~stage:"$unset" ~known:Vocabulary.all (List.map (fun name -> (name, Bson.Bool false)) names)

(* ---- $addFields ------------------------------------------------------------------------------------------------ *)

(* Every value with its path. In a nested object a name with a [$] is an operator, which stands alone. Only an empty object may
   meet other paths. *)
let leaves fields =
  let seen = ref seed and found = ref [] in
  let meets _ _ _ = refuse 40176 "specification contains two conflicting paths" in
  let leaf path v =
    Pace.step ();
    if v <> Bson.Document [] then seen := insert ~meets !seen path (Leaf Keep);
    found := (path, v) :: !found
  in
  let rec nested path (v : Bson.t) =
    match v with
    | Document (_ :: _ as fields) when not (List.exists (fun (name, _) -> Bson.is_operator_key name) fields) ->
      List.iter
        (fun (name, v) ->
          if String.contains name '.' then refuse 40183 "cannot use dotted field name '%s' in a sub object" name;
          if name = "" then refuse 40353 "FieldPath must not end with a '.'.";
          nested (path @ [ name ]) v)
        fields
    | Document (_ :: _ :: _) -> refuse 40181 "an expression specification must contain exactly one field, the name of the expression"
    | v -> leaf path v
  in
  List.iter (fun (name, v) -> nested (Path.names name) v) fields;
  List.rev !found

(* Where two paths meet the longer one counts, and of two that are the same the last one. *)
let rec longest there rest growth =
  match (there, rest) with Fork _, [] -> there | _, [] -> growth | _ -> Fork (insert ~meets:longest seed rest growth)

let add_fields ~stage ?(vars = Vars.none) ?late (spec : Bson.t) =
  match spec with
  | Document fields ->
    computing ~stage ~known:Vocabulary.all ~vars ?late @@ fun compute ->
    { none with tree = grown (List.fold_left (fun all (path, v) -> insert ~meets:longest all path (Leaf (compute v))) seed (leaves fields)) }
  | _ -> refuse 40272 "%s specification stage must be an object, got %s" stage (Schema.type_name spec)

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
      | Some (Compute _ | First _) when not others -> go (left - 1) rest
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
    (fun (k, node) ->
      let wanted = match node with (Compute _ | First _) when not others -> true | _ -> computes node && (match Wide.find there k with Nowhere -> true | At _ -> false) in
      if not wanted then None else match value others node root missing with v when v == missing -> None | v -> Some (k, v))
    tree.nodes

and value others node root v =
  match node with
  | Keep -> v
  | Drop -> missing
  | Compute { run = f; _ } | First { found = f; _ } -> f root
  | Tree tree -> inside others tree root v

and inside others tree root (v : Bson.t) =
  match v with
  | Document kvs -> Document (fields others tree root kvs)
  | Array l ->
    Pace.step ();
    Array (List.filter_map (fun v -> match inside others tree root v with v when v == missing -> None | v -> Some v) l)
  | _ when tree.computes -> Document (fields others tree root [])
  | v -> if others then v else missing

let[@tail_mod_cons] rec take n = function x :: l when n > 0 -> x :: take (n - 1) l | _ -> []
let rec drop n = function _ :: l when n > 0 -> drop (n - 1) l | l -> l

(* [f] gets the first array on the path, and what is left of the path there *)
let rec array_on path f (v : Bson.t) =
  match (path, v) with
  | _, Array l -> f path l
  | name :: rest, Document kvs ->
    let[@tail_mod_cons] rec in_first = function
      | (k, v) :: others when String.equal k name -> (k, array_on rest f v) :: others
      | field :: others -> field :: in_first others
      | [] -> []
    in
    Bson.Document (in_first kvs)
  | _ -> v

let rec shorten skip most path l =
  match path with
  | [] -> Bson.Array (take most (drop (if skip < 0 then List.length l + skip else skip) l))
  | _ ->
    Pace.step ();
    Array (List.map (function Bson.Document _ as d -> array_on path (shorten skip most) d | v -> v) l)

let only position _ l =
  match Option.map (List.nth_opt l) position with
  | Some (Some e) -> Bson.Array [ e ]
  | Some None -> refuse 51247 "positional operator '.$' element mismatch"
  | None -> refuse 51246 "positional operator '.$' couldn't find a matching element in the array"

let cut position doc (path, how) = array_on path (match how with Slice { skip; most } -> shorten skip most | Matched -> only position) doc

let apply ?position t (doc : Bson.t) =
  match doc with
  | Document kvs when t != none ->
    List.fold_left (cut position) (if t.others && List.is_empty t.tree.nodes then doc else Document (fields t.others t.tree doc kvs)) t.cuts
  | v -> v

let%fixture name k = Printf.sprintf "f%d" k
let%fixture numbers n f = List.init n (fun k -> (name k, f k))
let%fixture check_doc what expected got = Hunt_unit.check_eq what ~show:Bson.to_string ~equal:Bson.same ~expected ~got

(* a few and many, on both sides of where a table is made *)
let%fixture sizes = [ 1; 15; 16; 17; 40; 600 ]

let%fixture each f = List.iter (fun n -> f n (Printf.sprintf " (%d)" n)) sizes

let%test_unit "a projection" =
  let project p doc = apply (compile (Bson.doc p)) doc in
  each (fun n what ->
      let doc = Bson.doc (("_id", Bson.int 1) :: numbers (2 * n) Bson.int) in
      check_doc ("some" ^ what) (Bson.doc (("_id", Bson.int 1) :: numbers n Bson.int)) (project (List.rev (numbers n (fun _ -> Bson.int 1))) doc);
      check_doc ("the others" ^ what) (Bson.doc (("_id", Bson.int 1) :: List.init n (fun k -> (name (n + k), Bson.int (n + k))))) (project (numbers n (fun _ -> Bson.int 0)) doc);
      let made = List.init n (fun k -> ("g" ^ name k, Bson.str ("$" ^ name k))) in
      check_doc ("made" ^ what) (Bson.doc (("_id", Bson.int 1) :: List.init n (fun k -> ("g" ^ name k, Bson.int k)))) (project made doc))

(* ---- several $addFields, one after the other ------------------------------------------------------------------------------ *)

(* It stands where one of them found nothing for a field, until another one sets it there or the last one is done. *)
let hole = Bson.String "nothing yet"

let rec with_holes tree =
  let node = function
    | Compute c -> Compute { c with run = (fun root -> match c.run root with v when v == missing -> hole | v -> v) }
    | Tree tree -> Tree (with_holes tree)
    | node -> node
  in
  of_nodes (List.map (fun (name, n) -> (name, node n)) tree.nodes)

(* The fields inside of which one of them sets something. There can be holes nowhere else. *)
type inner = Inner of (string * inner) list

let rec inner trees =
  let all = List.concat_map (fun tree -> List.filter_map (function name, Tree inside -> Some (name, inside) | _ -> None) tree.nodes) trees in
  let within name = inner (List.filter_map (fun (n, tree) -> if String.equal n name then Some tree else None) all) in
  Inner (List.map (fun name -> (name, within name)) (List.sort_uniq String.compare (List.map fst all)))

let within name (Inner names) = if names = [] then None else List.assoc_opt name names

let rec has_hole inner (v : Bson.t) =
  match v with
  | Document kvs -> List.exists (fun (k, v) -> v == hole || match within k inner with Some inner -> has_hole inner v | None -> false) kvs
  | Array l -> List.exists (has_hole inner) l
  | _ -> false

let rec closed inner (v : Bson.t) : Bson.t =
  let field (k, v) = if v == hole then None else Some (k, match within k inner with Some inner -> closed inner v | None -> v) in
  match v with
  | Document kvs when has_hole inner v -> Document (List.filter_map field kvs)
  | Array l when has_hole inner v -> Array (List.map (closed inner) l)
  | v -> v

let in_turn ts =
  let names = List.concat_map (fun t -> List.map fst t.tree.nodes) ts in
  if List.compare_lengths (List.sort_uniq String.compare names) names = 0 then fun doc -> List.fold_left (fun doc t -> apply t doc) doc ts
  else
    let trees = List.map (fun t -> with_holes t.tree) ts in
    let closed = closed (inner trees) in
    let set doc tree = Bson.Document (fields true tree (closed doc) (Bson.fields doc)) in
    fun doc -> closed (List.fold_left set doc trees)

let positional t = List.exists (fun (_, cut) -> cut = Matched) t.cuts

let paths t = t.reads

let entered t =
  let rec inside tree =
    let one = function
      | name, Tree sub when sub.computes -> ( match inside sub with [] -> [ Path.kind_of name ] | paths -> List.map (fun path -> name ^ "." ^ path) paths)
      | _ -> []
    in
    List.concat_map one tree.nodes
  in
  inside t.tree

let only names = { none with others = false; tree = of_nodes (List.map (fun name -> (name, Keep)) names) }

let to_bson t : Bson.t =
  let rec fields tree = List.map field tree.nodes
  and field (name, node) = (name, match node with Tree tree -> Bson.Document (fields tree) | Drop -> Int 0 | Keep | Compute _ | First _ -> Int 1) in
  Document (if t.others || find "_id" t.tree <> None then fields t.tree else ("_id", Int 0) :: fields t.tree)

let names t =
  let is_kept (_, node) = match node with Keep -> true | Drop | Compute _ | Tree _ | First _ -> false in
  if (not t.others) && List.is_empty t.cuts && List.for_all is_kept t.tree.nodes then Some (List.map fst t.tree.nodes) else None

let tree t = t.tree
let asked t = List.filter_map (function _, First { inner; _ } -> Some inner | _ -> None) t.tree.nodes

let copies t =
  let rec all tree = List.for_all (function _, (Keep | Drop | First _) -> true | _, Compute _ -> false | _, Tree tree -> all tree) tree.nodes in
  all t.tree

let shows t name = match find name t.tree with None -> t.others | Some Drop -> false | Some _ -> true

type fate = Stays | Changes | Goes

let fate t path =
  let rec go tree names =
    match find (List.hd names) tree with
    | None -> if t.others then Stays else Goes
    | Some Keep -> Stays
    | Some (Drop | Compute _) -> Goes
    | Some (First _) -> Changes
    | Some (Tree tree) -> (
      match List.tl names with
      | [ "\000" ] when t.others && not tree.computes -> Stays
      | name :: _ as names when name >= ":" -> go tree names
      | _ -> Changes)
  in
  go t.tree (String.split_on_char '.' path)
