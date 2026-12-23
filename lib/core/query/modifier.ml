open Refused

let missing = Fold.missing

type filter = { identifier : string; test : Bson.t -> bool; mutable used : bool }

(* The operators at the ends of their paths. A place has others below it by the names of fields, one of which may be that of
   the matched element, or by what the elements of an array have to pass. *)
type tree = Leaf of Operator.t | Fields of fields | Elements of { array : string; picked : (filter * tree) list  (** of [$[]] and [$[x]] *) }
and fields = { named : (string * tree) list; matched : tree option  (** of [$] *) }

type t =
  | Operators of { children : (string * tree) list; guarded : bool  (** one is at a name that is not free: [_id], [$ref] *) }
  | Replacement of (insert:bool -> Bson.t)
  | Pipeline of (Bson.t -> Bson.t)

(* ---- several paths ------------------------------------------------------------------------------ *)

(* The fields of a document are taken in this order, and new ones appear in it: numbers by their size, others by their bytes. *)
let compare_names a b =
  let number s = s <> "" && s.[0] >= '1' && s.[0] <= '9' in
  let longer = String.length a - String.length b in
  if longer <> 0 && number a && number b then longer else String.compare a b

let compare_filters a b = String.compare a.identifier b.identifier

(* [f] is given what is there under the key *)
let rec place compare key f = function
  | [] -> [ (key, f None) ]
  | ((k, v) as e) :: rest as l -> (
    match compare key k with
    | 0 -> (k, f (Some v)) :: rest
    | c when c < 0 -> (key, f None) :: l
    | _ -> e :: place compare key f rest)

let path_of names = String.concat "." (List.rev names)

(* An element can be meant by its number, by $ and by filters at once, so trees can meet while a document is updated. *)
let rec merge path a b =
  let add compare name all (key, tree) = place compare key (function None -> tree | Some there -> merge (name key :: path) there tree) all in
  match (a, b) with
  | Fields a, Fields b ->
    let matched = match (a.matched, b.matched) with Some x, Some y -> Some (merge ("$" :: path) x y) | None, m | m, None -> m in
    Fields { named = List.fold_left (add compare_names Fun.id) a.named b.named; matched }
  | Elements a, Elements b -> Elements { a with picked = List.fold_left (add compare_filters (fun f -> "$[" ^ f.identifier ^ "]")) a.picked b.picked }
  | _ -> refuse 40 "Update created a conflict at '%s'" (path_of path)

(* ---- changing a value ------------------------------------------------------------------------------ *)

let rec field_of name = function [] -> None | ((k, _) as field) :: rest -> if String.equal k name then Some field else field_of name rest

(* The fields, of which some have [changed] to another value or to none, and behind them those that were [added], last to first. *)
let[@tail_mod_cons] rec with_fields changed added fields =
  match (changed, added, fields) with
  | [], [], _ -> fields
  | _, _, [] -> List.rev added
  | _, _, ((name, _) as field) :: rest -> (
    match List.assq_opt field changed with
    | None -> field :: with_fields changed added rest
    | Some v ->
      let changed = List.remove_assq field changed in
      if v == missing then with_fields changed added rest else (name, v) :: with_fields changed added rest)

let[@tail_mod_cons] rec set_element i v = function
  | _ :: rest when i = 0 -> v :: rest
  | e :: rest -> e :: set_element (i - 1) v rest
  | [] when i = 0 -> [ v ]
  | [] -> Bson.Null :: set_element (i - 1) v []

let children (c : Operator.context) named = function
  | None -> named
  | Some tree -> (
    match c.matched with
    | Some i ->
      let name = string_of_int i in
      place compare_names name (function None -> tree | Some there -> merge [ name ] there tree) named
    | None -> refuse 2 "The positional operator did not find the match needed from the query.")

(* what is to be done to an element, by all filters that it passes *)
let rec picks place e = function
  | [] -> None
  | (filter, tree) :: more ->
    if filter.test e then match picks place e more with None -> Some tree | Some other -> Some (merge [ place ] tree other) else picks place e more

(* The value a place has afterwards, by == the same if nothing changes. *)
let rec change c place tree (v : Bson.t) : Bson.t =
  match (tree, v) with
  | Leaf operator, _ -> Option.value ~default:v (operator.change c v)
  | Fields { named; matched }, Document fields ->
    let after = in_fields c fields (children c named matched) in
    if after == fields then v else Document after
  | Fields { named; matched }, Array elements ->
    let after = List.fold_left (in_elements c place) elements (children c named matched) in
    if after == elements then v else Array after
  | Fields { named; matched }, _ -> List.iter (fun child -> no_place c place v child) (children c named matched); v
  | Elements { picked; _ }, Array elements ->
    let changed = ref false in
    let element e =
      match picks place e picked with
      | None -> e
      | Some tree -> ( match change c place tree e with v when v == e -> e | v -> changed := true; if v == missing then Null else v)
    in
    let after = List.map element elements in
    if !changed then Array after else v
  | Elements _, _ -> refuse 2 "Cannot apply array updates to non-array element %s: %s" place (Bson.to_string v)

and in_fields c fields children =
  let rec ask changed added = function
    | [] -> with_fields changed added fields
    | (name, tree) :: rest -> (
      match field_of name fields with
      | Some ((_, old) as field) -> ( match change c name tree old with v when v == old -> ask changed added rest | v -> ask ((field, v) :: changed) added rest)
      | None -> ( match create c tree with v when v == missing -> ask changed added rest | v -> ask changed ((name, v) :: added) rest))
  in
  ask [] [] children

and in_elements c place elements ((name, tree) as child) =
  match Operator.index name with
  | -1 -> no_place c place (Array elements) child; elements
  | i -> (
    match List.nth_opt elements i with
    | Some old -> ( match change c name tree old with v when v == old -> elements | v -> set_element i (if v == missing then Null else v) elements)
    | None -> (
      match create c tree with
      | v when v == missing -> elements
      | v ->
        if i - List.length elements > 1_500_000 then refuse 34 "can't backfill more than 1500000 elements";
        set_element i v elements))

(* Where there is nothing yet. [refused] is called when something would come to a place that cannot be. *)
and create ?refused c tree : Bson.t =
  match tree with
  | Leaf operator ->
    let v = Option.value ~default:missing (operator.change c missing) in
    if v != missing || (match operator.kind with Takes -> true | _ -> false) then Option.iter (fun refused -> refused ()) refused;
    v
  | Fields { named; matched } -> (
    let field (name, tree) = match create ?refused c tree with v when v == missing -> None | v -> Some (name, v) in
    match List.filter_map field (children c named matched) with [] -> missing | fields -> Document fields)
  | Elements { array; _ } -> refuse 2 "The path '%s' must exist in the document in order to apply array updates." array

and no_place c place v (name, tree) =
  ignore (create c tree ~refused:(fun () -> refuse 28 "Cannot create field '%s' in element {%s: %s}" name place (Bson.to_string v)))

(* ---- whole documents ---------------------------------------------------------------------------------- *)

let immutable () = refuse 66 "Performing an update on the path '_id' would modify the immutable field '_id'"

(* A name with a dollar is for a reference: $ref, $id and perhaps $db, one after the other. *)
let check_name before name (v : Bson.t) rest =
  match (name, v) with
  | "$ref", String _ -> ( match rest with ("$id", _) :: _ -> () | _ -> refuse 55 "The DBRef $ref field must be followed by a $id field")
  | "$id", _ -> if before <> "$ref" then refuse 55 "Found $id field without a $ref before it, which is invalid."
  | "$db", String _ -> if before <> "$id" then refuse 55 "Found $db field without a $id before it, which is invalid."
  | ("$ref" | "$db"), _ -> refuse 55 "The DBRef %s field must be a String, not a %s" name (Schema.type_name v)
  | _ ->
    if Bson.is_operator_key name then
      refuse 52 "The dollar ($) prefixed field '%s' in '%s' is not allowed in the context of an update's replacement document." name name

(* each field with the name before it and the fields behind it *)
let scan check fields =
  let rec go before = function [] -> () | (name, v) :: rest -> check before name v rest; go name rest in
  go "" fields

let rec check_deep : Bson.t -> unit = function
  | Document fields -> scan (fun before name v rest -> check_name before name v rest; check_deep v) fields
  | Array l -> List.iter check_deep l
  | _ -> ()

let check_id (id : Bson.t) = match id with Array _ | Regex _ -> Id.check id | _ -> check_deep id
let becomes_array () = refuse 54 "After applying the update to the document, the (immutable) field '_id' was found to be an array or array descendant."

let is_guarded (name, _) = name = "_id" || Bson.is_operator_key name

let at_top (c : Operator.context) fields ((name, tree) as child) =
  let after = in_fields c fields [ child ] in
  if after != fields then begin
    let there = List.mem_assoc name fields in
    (match tree with
     | _ when name = "_id" && there -> immutable ()
     | Leaf { kind = Pushes _; _ } when name = "_id" -> becomes_array ()
     | _ -> ());
    let writes = match tree with Leaf { kind = Takes; _ } -> false | Leaf _ -> true | _ -> not there in
    if Bson.is_operator_key name && writes && not c.insert then
      scan (fun before n v rest -> if String.equal n name then check_name before n v rest) after
  end;
  after

(* A document that takes the place of another keeps its _id. *)
let instead (c : Operator.context) (given : Bson.t) =
  if Bson.same given c.doc then c.doc
  else begin
    let old = Bson.get c.doc "_id" in
    let doc = match (old, Bson.get given "_id") with Some id, None -> Bson.Document (("_id", id) :: Bson.fields given) | _ -> Id.first given in
    let check id =
      (match id with Bson.Array _ when c.insert -> becomes_array () | _ -> if not c.insert then check_id id);
      match old with Some old when not (Bson.equal old id) -> immutable () | _ -> ()
    in
    Option.iter check (Bson.get doc "_id");
    doc
  end

let run (c : Operator.context) t =
  match t with
  | Replacement given -> instead c (given ~insert:c.insert)
  | Pipeline f -> instead c (f c.doc)
  | Operators { children; guarded } ->
    let fields = Bson.fields c.doc in
    let after = if guarded then List.fold_left (at_top c) fields children else in_fields c fields children in
    if after == fields then c.doc else Document after

let apply ?position t doc = run { doc; insert = false; matched = position } t

let positional t =
  let rec go = function
    | Leaf _ -> false
    | Fields { named; matched } -> matched <> None || List.exists (fun (_, tree) -> go tree) named
    | Elements { picked; _ } -> List.exists (fun (_, tree) -> go tree) picked
  in
  match t with Operators { children; _ } -> List.exists (fun (_, tree) -> go tree) children | _ -> false

(* ---- what it did --------------------------------------------------------------------------------------------- *)

(* What did not change is the same by ==. So is a null that was written again. *)
let stayed c tree v w = v == w && match tree with Leaf operator -> operator.change c v = None | _ -> true

(* Below a place whose value is another one now. *)
let rec below c tree (before : Bson.t) (after : Bson.t) : Delta.change =
  match (tree, before, after) with
  | Leaf { kind = Pushes appends; _ }, Array old, Array elements when appends (List.length old) ->
    let n = List.length old in
    Within (Delta.elements (List.filteri (fun i _ -> i >= n) (List.mapi (fun i v -> (i, Delta.New v)) elements)))
  | Fields { named; matched }, Document old, Document fields ->
    let field (name, tree) = Option.map (fun change -> (name, change)) (between c tree (Bson.field name old) (Bson.field name fields)) in
    Within (Delta.fields (List.filter_map field (children c named matched)))
  | Fields { named; matched }, Array old, Array elements ->
    let element (name, tree) =
      match Operator.index name with
      | -1 -> None
      | i -> Option.map (fun change -> (i, change)) (between c tree (List.nth_opt old i) (List.nth_opt elements i))
    in
    Within (Delta.elements (List.filter_map element (children c named matched)))
  | Elements { picked; array }, Array old, Array elements -> (
    let element i (v, w) = Option.map (fun tree -> (i, (tree, v, w))) (picks array v picked) in
    let matched = List.filter_map Fun.id (List.mapi element (List.combine old elements)) in
    match (matched, List.filter (fun (_, (tree, v, w)) -> not (stayed c tree v w)) matched) with
    | [ (i, (tree, v, w)) ], _ -> Within (Delta.elements [ (i, below c tree v w) ])
    | _, [ (i, (_, _, w)) ] -> Within (Delta.elements [ (i, Is w) ])
    | _ -> Is after)
  | _ -> Is after

and between c tree before after =
  match (before, after) with
  | None, None -> None
  | Some _, None -> Some Delta.Gone
  | None, Some v -> Some (New v)
  | Some v, Some w -> if stayed c tree v w then None else Some (below c tree v w)

let delta ?position t ~before ~after =
  match t with
  | Replacement _ -> None
  | Pipeline _ -> Delta.between ~before ~after
  | Operators { children; _ } -> (
    match below { doc = before; insert = false; matched = position } (Fields { named = children; matched = None }) before after with Within t -> Some t | _ -> None)

(* ---- compiling --------------------------------------------------------------------------------------------- *)

let every = { identifier = ""; test = (fun _ -> true); used = true }

let filters specs =
  let filter spec =
    let selector = Operator.selector spec in
    match Matcher.fields selector with
    | Some [ name ] ->
      let letter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') in
      if name = "" || name.[0] < 'a' || name.[0] > 'z' || not (String.for_all letter name) then
        refuse 2 "The top-level field name of an array filter must be an alphanumeric string beginning with a lowercase letter, found '%s'" name;
      { identifier = name; test = (fun e -> Matcher.matches selector (Document [ (name, e) ])); used = false }
    | _ -> refuse 9 "Error parsing array filter :: caused by :: Expected a single top-level field name in %s" (Bson.to_string spec)
  in
  let add all spec =
    let f = filter spec in
    if List.exists (fun g -> g.identifier = f.identifier) all then refuse 9 "Found multiple array filters with the same top-level field name %s" f.identifier;
    f :: all
  in
  List.fold_left add [ every ] specs

type step = Field of string | Matched | Filtered of string

let step name =
  let n = String.length name in
  if n = 0 || name.[0] <> '$' then Field name
  else if n = 1 then Matched
  else if n > 2 && name.[1] = '[' && name.[n - 1] = ']' then Filtered (String.sub name 2 (n - 3))
  else Field name

let is_field = function Field _ -> true | _ -> false

let steps path =
  let steps = List.map step (String.split_on_char '.' path) in
  if List.exists (function Field "" -> true | _ -> false) steps then
    refuse 56 "The update path '%s' contains an empty field name, which is not allowed." path;
  if List.length (List.filter (function Matched -> true | _ -> false) steps) > 1 then
    refuse 2 "Too many positional (i.e. '$') elements found in path '%s'" path;
  if List.hd steps = Matched then refuse 2 "Cannot have positional (i.e. '$') element in the first position in path '%s'" path;
  steps

(* The tree with one operator more. [above] has the names on the way, the last first. *)
let rec plant ~filter ~conflict operator above steps (there : tree option) =
  let conflicts () = raise (conflict (path_of above)) in
  let fields () = match there with None -> { named = []; matched = None } | Some (Fields f) -> f | _ -> conflicts () in
  let below name = plant ~filter ~conflict operator (name :: above) in
  match (steps, there) with
  | [], None -> Leaf operator
  | [], Some _ | _, Some (Leaf _) -> conflicts ()
  | Field name :: rest, _ -> let f = fields () in Fields { f with named = place compare_names name (below name rest) f.named }
  | Matched :: rest, _ -> let f = fields () in Fields { f with matched = Some (below "$" rest f.matched) }
  | Filtered id :: rest, _ ->
    let picked = match there with None -> [] | Some (Elements e) -> e.picked | _ -> conflicts () in
    Elements { array = path_of above; picked = place compare_filters (filter id) (below ("$[" ^ id ^ "]") rest) picked }

let add filters tree path steps operator =
  (match steps with
   | Filtered _ :: _ -> refuse 2 "Cannot have array filter identifier (i.e. '$[<id>]') element in the first position in path '%s'" path
   | _ -> ());
  let filter id =
    match List.find_opt (fun f -> f.identifier = id) filters with
    | Some f -> f.used <- true; f
    | None -> refuse 2 "No array filter found for identifier '%s' in path '%s'" id path
  in
  let conflict place = Refused (40, Printf.sprintf "Updating the path '%s' would create a conflict at '%s'" path place) in
  Some (plant ~filter ~conflict operator [] steps tree)

let rename filters tree path (operand : Bson.t) =
  let source = steps path in
  let tree = add filters tree path source (Operator.compile "$unset" Null) in
  let into = match operand with String s -> s | _ -> refuse 2 "The 'to' field for $rename must be a string: %s: %s" path (Bson.to_string operand) in
  if String.contains into '\000' then refuse 9867600 "Field name can't contain null bytes";
  let target = steps into in
  let below a b = String.starts_with ~prefix:(a ^ ".") b in
  if path = into || below path into || below into path then refuse 2 "The source and target field for $rename must not be on the same path: %s: %s" path into;
  if not (List.for_all is_field source && List.for_all is_field target) then refuse 2 "The source and target field for $rename may not be dynamic: %s: %s" path into;
  add filters tree into target (Operator.rename ~from:path ~into)

let operators ?now filters tree (name, (operands : Bson.t)) =
  let one =
    if name = "$rename" then rename filters
    else
      let compile = Operator.compile ?now name in
      fun tree path operand -> let steps = steps path in add filters tree path steps (compile operand)
  in
  match operands with
  | Document l -> List.fold_left (fun tree (path, operand) -> one tree path operand) tree l
  | v ->
    refuse 9 "Modifiers operate on fields but we found type %s instead. For example: {$mod: {<field>: ...}} not {%s: %s}" (Schema.type_name v) name (Bson.to_string v)

let replace ?(verbatim = false) (doc : Bson.t) =
  let fields = Bson.fields doc in
  let dollars = List.exists (fun (name, _) -> Bson.is_operator_key name) fields in
  Replacement
    (fun ~insert ->
      if dollars && not insert then scan (fun before name v rest -> if name = "_id" then check_id v else check_name before name v rest) fields;
      if verbatim then doc else Calendar.stamp doc)

let compile ?vars ?filters:(specs = []) ?verbatim (update : Bson.t) =
  match update with
  | Array stages ->
    if specs <> [] then refuse 9 "arrayFilters may not be specified for pipeline-style updates";
    Pipeline (Stage.update ?vars stages)
  | Document fields -> (
    let filters = filters specs in
    match fields with
    | (name, _) :: _ when Bson.is_operator_key name ->
      let now = match Option.bind vars (List.assoc_opt "NOW") with Some { contents = Bson.Date ms } -> Some ms | _ -> None in
      let tree = List.fold_left (operators ?now filters) None fields in
      List.iter (fun f -> if not f.used then refuse 9 "The array filter for identifier '%s' was not used in the update" f.identifier) filters;
      let children = match tree with Some (Fields f) -> f.named | _ -> [] in
      Operators { children; guarded = List.exists is_guarded children }
    | _ -> replace ?verbatim update)
  | _ -> refuse 9 "Update argument must be either an object or an array"

(* ---- a new document ------------------------------------------------------------------------------------------ *)

(* What a selector says that a document has. *)
let equalities selector =
  let said = function Matcher.Field (path, Eq v) -> Some (path, v) | _ -> None in
  List.filter_map said (match Matcher.simplified selector with And l -> l | node -> [ node ])

let rec has_expr (selector : Bson.t) =
  match selector with
  | Document l -> List.exists (fun (name, v) -> name = "$expr" || (List.mem name [ "$and"; "$or"; "$nor" ] && has_expr v)) l
  | Array l -> List.exists has_expr l
  | _ -> false

let seed c equalities =
  let set tree (path, v) =
    if path = "" then refuse 20 "Cannot infer query fields to set from an empty path";
    let conflict place = Refused (54, Printf.sprintf "cannot infer query fields to set, both '%s' and '%s' are matched" path place) in
    let steps = List.map (fun name -> Field name) (String.split_on_char '.' path) in
    Some (plant ~filter:(fun _ -> every) ~conflict (Operator.compile "$set" v) [] steps tree)
  in
  match List.fold_left set None equalities with None -> Bson.Document [] | Some tree -> Id.first (create c tree)

let check_upsert selector = if has_expr (Matcher.source selector) then refuse 224 "$expr is not allowed in the query predicate for an upsert"

let insert t selector =
  let of_id (path, _) =
    if String.starts_with ~prefix:"_id." path then refuse 111 "field at '_id' must be exactly specified, field at sub-path '%s' found" path;
    path = "_id"
  in
  let equalities = match t with Replacement _ -> List.filter of_id (equalities selector) | _ -> equalities selector in
  let c : Operator.context = { doc = Null; insert = true; matched = None } in
  let doc = Id.first (run { c with doc = seed c equalities } t) in
  Option.iter check_id (Bson.get doc "_id");
  doc
