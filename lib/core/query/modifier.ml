open Refused
module Names = Edit.Names

type part = Free of Edit.t | Guarded of string * Edit.tree

type t =
  | Operators of { edit : Edit.t; parts : part list  (** the same, but for names that are not free by themselves: [_id], [$ref] *) }
  | Replacement of (insert:bool -> Bson.t)
  | Pipeline of (Bson.t -> Bson.t)

(* ---- whole documents ---------------------------------------------------------------------------------- *)

let immutable () = refuse 66 "Performing an update on the path '_id' would modify the immutable field '_id'"
let altered id = refuse 66 "After applying the update, the (immutable) field '_id' was found to have been altered to _id: %s" (Bson.to_string id)

(* A name with a dollar is for a reference: $ref, then $id, and perhaps $db. Each vouches for those before it.
   [above] has the names on the way to it, the last first. *)
let rec check_name ?(above = []) before ((name, (v : Bson.t)) as field) rest =
  let text () = match v with String _ -> () | _ -> refuse 55 "The DBRef %s field must be a String, not a %s" name (Schema.type_name v) in
  let behind wanted =
    match before with
    | ((there, _) as one) :: before when there = wanted -> check_name ~above before one (field :: rest)
    | _ -> refuse 55 "Found %s field without a %s before it, which is invalid." name wanted
  in
  match name with
  | "$ref" -> text (); ( match rest with ("$id", _) :: _ -> () | _ -> refuse 55 "The DBRef $ref field must be followed by a $id field")
  | "$id" -> behind "$ref"
  | "$db" -> text (); behind "$id"
  | _ ->
    if Bson.is_operator_key name then
      refuse 52
        "The dollar ($) prefixed field '%s' in '%s' is not allowed in the context of an update's replacement document. Consider using an \
         aggregation pipeline with $replaceWith."
        name
        (String.concat "." (List.rev (name :: above)))

(* each field with those before it, the last first, and those behind it *)
let scan check fields =
  let rec go before = function [] -> () | field :: rest -> check before field rest; go (field :: before) rest in
  go [] fields

let rec check_deep above : Bson.t -> unit = function
  | Document fields -> scan (fun before ((name, v) as field) rest -> check_name ~above before field rest; check_deep (name :: above) v) fields
  | Array l -> List.iter (check_deep above) l
  | _ -> ()

let check_id (id : Bson.t) = match id with Array _ | Regex _ -> Id.check id | _ -> check_deep [ "_id" ] id
let becomes_array () = refuse 54 "After applying the update to the document, the (immutable) field '_id' was found to be an array or array descendant."

let is_guarded name _ = name = "_id" || Bson.is_operator_key name

let guarded (c : Operator.context) fields name tree =
  let after = Edit.apply c (Names.singleton name tree) fields in
  if after != fields then begin
    let there = List.mem_assoc name fields in
    (match (tree : Edit.tree) with
     | _ when name = "_id" && there -> immutable ()
     | Leaf { kind = Pushes _; _ } when name = "_id" -> becomes_array ()
     | _ -> ());
    let writes = match tree with Leaf { kind = Takes; _ } -> false | Leaf _ -> true | _ -> not there in
    if Bson.is_operator_key name && writes && not c.insert then
      scan (fun before field rest -> if String.equal (fst field) name then check_name before field rest) after
  end;
  after

(* A document that takes the place of another keeps its _id. One that comes without it is a change even if all else is the same,
   but for an empty one in the place of an empty one. *)
let instead (c : Operator.context) (given : Bson.t) =
  let is_same = match (given, c.doc) with Document [], Document [ ("_id", _) ] -> not c.insert | _ -> Bson.same given c.doc in
  if is_same then c.doc
  else begin
    let old = Bson.get c.doc "_id" in
    let doc = match (old, Bson.get given "_id") with Some id, None -> Bson.Document (("_id", id) :: Bson.fields given) | _ -> Id.first given in
    let check id =
      (match id with Bson.Array _ when c.insert -> becomes_array () | _ -> if not c.insert then check_id id);
      match old with Some old when not (Bson.equal old id) -> altered id | _ -> ()
    in
    Option.iter check (Bson.get doc "_id");
    doc
  end

let run (c : Operator.context) t =
  match t with
  | Replacement given -> instead c (given ~insert:c.insert)
  | Pipeline f -> instead c (f c.doc)
  | Operators { parts; _ } ->
    let part fields = function Free edit -> Edit.apply c edit fields | Guarded (name, tree) -> guarded c fields name tree in
    let fields = Bson.fields c.doc in
    let after = List.fold_left part fields parts in
    if after == fields then c.doc else Document after

let apply ?position t doc = run (Operator.context ?matched:position ~insert:false doc) t

let positional = function Operators { edit; _ } -> Edit.positional edit | _ -> false

let delta ?position t ~before ~after =
  match t with
  | Replacement _ -> None
  | Pipeline _ -> Delta.between ~before ~after
  | Operators { edit; _ } ->
    let context = Operator.context ?matched:position ~insert:false before in
    Some (Edit.delta context edit ~before:(Bson.fields before) ~after:(Bson.fields after))

(* ---- compiling --------------------------------------------------------------------------------------------- *)

let every : Edit.filter = { identifier = ""; test = (fun _ -> true); used = true }

let filters ?collation specs =
  let wrong code fmt = Printf.ksprintf (refuse code "Error parsing array filter :: caused by :: %s") fmt in
  let filter spec : Edit.filter =
    let selector = match Operator.selector ?collation spec with selector -> selector | exception Refused (code, why) -> wrong code "%s" why in
    match Option.map List.rev (Matcher.fields selector) with
    | Some [ name ] ->
      let letter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') in
      if name = "" || name.[0] < 'a' || name.[0] > 'z' || not (String.for_all letter name) then
        wrong 2 "The top-level field name must be an alphanumeric string beginning with a lowercase letter, found '%s'" name;
      { identifier = name; test = (fun e -> Matcher.matches selector (Document [ (name, e) ])); used = false }
    | Some (one :: other :: _) -> wrong 9 "Expected a single top-level field name, found '%s' and '%s'" one other
    | Some [] | None -> refuse 9 "Cannot use an expression without a top-level field name in arrayFilters"
  in
  let add all spec =
    let f = filter spec in
    if List.exists (fun (other : Edit.filter) -> other.identifier = f.identifier) all then
      refuse 9 "Found multiple array filters with the same top-level field name %s" f.identifier;
    f :: all
  in
  List.fold_left add [ every ] specs

let step name : Edit.step =
  let n = String.length name in
  if n = 0 || name.[0] <> '$' then Field name
  else if n = 1 then Matched
  else if n > 2 && name.[1] = '[' && name.[n - 1] = ']' then Filtered (String.sub name 2 (n - 3))
  else Field name

let steps path =
  if path = "" then refuse 56 "An empty update path is not valid.";
  Path.check_length path;
  let steps = List.map step (String.split_on_char '.' path) in
  let matched = function Edit.Matched -> true | _ -> false in
  if List.exists (function Edit.Field "" -> true | _ -> false) steps then
    refuse 56 "The update path '%s' contains an empty field name, which is not allowed." path;
  if List.length (List.filter matched steps) > 1 then refuse 2 "Too many positional (i.e. '$') elements found in path '%s'" path;
  if matched (List.hd steps) then refuse 2 "Cannot have positional (i.e. '$') element in the first position in path '%s'" path;
  steps

let add filters edit path steps operator =
  let filter id =
    match List.find_opt (fun (f : Edit.filter) -> f.identifier = id) filters with
    | Some f -> f.used <- true; f
    | None -> refuse 2 "No array filter found for identifier '%s' in path '%s'" id path
  in
  let conflict place = Refused (40, Printf.sprintf "Updating the path '%s' would create a conflict at '%s'" path place) in
  match (steps : Edit.step list) with
  | Field name :: steps -> Edit.add ~filter ~conflict operator name steps edit
  | _ -> refuse 2 "Cannot have array filter identifier (i.e. '$[<id>]') element in the first position in path '%s'" path

let rename filters edit path (operand : Bson.t) =
  let source = steps path in
  let edit = add filters edit path source (Operator.compile "$unset" ~path Null) in
  let into = match operand with String s -> s | _ -> refuse 2 "The 'to' field for $rename must be a string: %s: %s" path (Bson.to_string operand) in
  if String.contains into '\000' then refuse 9867600 "Field name can't contain null bytes";
  let target = steps into in
  let below a b = String.starts_with ~prefix:(a ^ ".") b in
  if path = into then refuse 2 "The source and target field for $rename must differ: %s: %s" path (Bson.to_string operand);
  if below path into || below into path then
    refuse 2 "The source and target field for $rename must not be on the same path: %s: %s" path (Bson.to_string operand);
  let fixed which path = List.iter (function Edit.Field _ -> () | _ -> refuse 2 "The %s field for $rename may not be dynamic: %s" which path) in
  fixed "source" path source;
  fixed "destination" into target;
  add filters edit into target (Operator.rename ~from:path ~into)

let operators ?now ?collation filters edit (name, (operands : Bson.t)) =
  let one =
    if name = "$rename" then rename filters
    else
      let compile = Operator.compile ?now ?collation name in
      fun edit path operand -> let steps = steps path in add filters edit path steps (compile ~path operand)
  in
  match operands with
  | Document l -> List.fold_left (fun edit (path, operand) -> one edit path operand) edit l
  | v ->
    refuse 9 "Modifiers operate on fields but we found type %s instead. For example: {$mod: {<field>: ...}} not {%s: %s}" (Schema.type_name v)
      name (Bson.to_string v)

let replace ?(verbatim = false) (doc : Bson.t) =
  let fields = Bson.fields doc in
  let dollars = List.exists (fun (name, _) -> Bson.is_operator_key name) fields in
  Replacement
    (fun ~insert ->
      let check before ((name, v) as field) rest = if name = "_id" then check_id v else check_name before field rest in
      if dollars && not insert then scan check fields;
      if verbatim then doc else Calendar.stamp doc)

(* in their order, the last first *)
let apart name tree parts =
  let alone parts tree = Guarded (name, tree) :: parts in
  match parts with
  (* an _id can be made and not changed, and the second operator in it does that *)
  | _ when name = "_id" -> List.fold_left alone parts (Edit.apart tree)
  | _ when is_guarded name tree -> alone parts tree
  | Free edit :: parts -> Free (Names.add name tree edit) :: parts
  | _ -> Free (Names.singleton name tree) :: parts

(* as with {!Vocabulary}, most pages have none *)
let by_pipelines : (vars:Vars.t -> Bson.t list -> Bson.t -> Bson.t) option ref = ref None

let whole () =
  Vocabulary.whole ();
  if Option.is_none !by_pipelines then by_pipelines := Some (fun ~vars stages -> Stage.update ~vars stages)

let plain ?(vars = Vars.none) ?filters:(specs = []) ?verbatim (update : Bson.t) =
  match update with
  | Array stages ->
    if specs <> [] then refuse 9 "arrayFilters may not be specified for pipeline-style updates";
    (match !by_pipelines with
     | Some update -> Pipeline (update ~vars stages)
     | None -> refuse Vocabulary.missing "this program has left out updates by a pipeline, which Query.Modifier.whole () brings back")
  | Document fields -> (
    let collation = vars.collation in
    let filters = filters ?collation specs in
    match fields with
    | (name, _) :: _ when Bson.is_operator_key name ->
      let now = match Vars.find vars "NOW" with Some { contents = Bson.Date ms } -> Some ms | _ -> None in
      let edit = List.fold_left (operators ?now ?collation filters) Names.empty fields in
      let unused (f : Edit.filter) =
        if not f.used then refuse 9 "The array filter for identifier '%s' was not used in the update %s" f.identifier (Bson.to_string update)
      in
      List.iter unused filters;
      Operators { edit; parts = (if Names.exists is_guarded edit then List.rev (Names.fold apart edit []) else [ Free edit ]) }
    | _ -> replace ?verbatim update)
  | _ -> refuse 9 "Update argument must be either an object or an array"

let compile ?vars ?filters ?verbatim update = whole (); plain ?vars ?filters ?verbatim update

(* ---- a new document ------------------------------------------------------------------------------------------ *)

(* What a selector says that a document has. *)
let equalities selector =
  let said = function
    | Selector.Field (path, c) -> ( match Selector.written c with Eq v, _ -> Some (path, v) | _ -> None)
    | _ -> None
  in
  List.filter_map said (match Matcher.simplified selector with And l -> l | node -> [ node ])

let seed c equalities =
  let twice path =
    let nested (other, _) =
      let below a b = String.starts_with ~prefix:(b ^ ".") a in
      if below other path then Some (other, path) else if below path other then Some (path, other) else None
    in
    match List.find_map nested equalities with
    | Some (inner, outer) -> Printf.sprintf "both paths '%s' and '%s' are matched" inner outer
    | None -> Printf.sprintf "path '%s' is matched twice" path
  in
  let set edit (path, v) =
    if path = "" then refuse 20 "Cannot infer query fields to set from an empty path";
    let conflict _ = Refused (54, "cannot infer query fields to set, " ^ twice path) in
    let names = String.split_on_char '.' path in
    Edit.add ~filter:(fun _ -> every) ~conflict (Operator.compile "$set" ~path v) (List.hd names) (List.map (fun name -> Edit.Field name) (List.tl names))
      edit
  in
  Id.first (Document (Edit.apply c (List.fold_left set Names.empty equalities) []))

let check_many = function Replacement _ -> refuse 9 "multi update is not supported for replacement-style update" | _ -> ()

let check_upsert selector =
  if Operator.uses "$expr" (Matcher.source selector) then refuse 224 "$expr is not allowed in the query predicate for an upsert"

let insert t selector =
  let of_id (path, _) =
    if String.starts_with ~prefix:"_id." path then refuse 111 "field at '_id' must be exactly specified, field at sub-path '%s' found" path;
    path = "_id"
  in
  let equalities = match t with Replacement _ -> List.filter of_id (equalities selector) | _ -> equalities selector in
  let making = Operator.context ~insert:true in
  let doc = Id.first (run (making (seed (making Null) equalities)) t) in
  Option.iter check_id (Bson.get doc "_id");
  doc
