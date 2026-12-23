open Query

let is_one w c = match Catalog.kind w c with View _ -> true | Ordinary | Capped _ | Clustered _ | Series _ -> false
let most = 20

let below catalog w c =
  let rec go n (c : Catalog.collection) stages =
    match Catalog.kind w c with
    | View _ when n >= most -> Refused.refuse 165 "View depth too deep or view cycle detected; maximum depth is %d" most
    | View { on; pipeline } -> go (n + 1) (Catalog.collection catalog on) (pipeline @ stages)
    | Ordinary | Capped _ | Clustered _ | Series _ -> (c, stages)
  in
  go 1 c []

let refuse w (c : Catalog.collection) = if is_one w c then Refused.refuse 166 "%s is a view, not a collection" c.name

(* ---- what there can be ----------------------------------------------------------------------------- *)

(* the collections that stages read besides the one they begin with *)
let rec others stages = List.concat_map read_by stages

and read_by : Bson.t -> string list = function
  | Document [ (("$lookup" | "$graphLookup"), spec) ] -> Option.to_list (Bson.get_string spec "from") @ within spec
  | Document [ ("$unionWith", String name) ] -> [ name ]
  | Document [ ("$unionWith", spec) ] -> Option.to_list (Bson.get_string spec "coll") @ within spec
  | Document [ ("$facet", Document facets) ] -> List.concat_map (function _, Bson.Array stages -> others stages | _ -> []) facets
  | _ -> []

and within spec = others (Option.value ~default:[] (Bson.get_list spec "pipeline"))

let all_read catalog w names =
  let rec add known name =
    if List.mem name known then known
    else
      match Option.map (Catalog.kind w) (Catalog.existing ~within:w catalog name) with
      | Some (View { on; pipeline }) -> List.fold_left add (name :: known) (on :: others pipeline)
      | _ -> name :: known
  in
  List.fold_left add [] names

let check_stages ~shown name pipeline =
  let writes n : Bson.t -> unit = function
    | Document [ (("$out" | "$merge") as stage, _) ] ->
      Refused.refuse 167 "The aggregation stage %s in location %d of the pipeline cannot be used in the view definition of %s because it writes to disk"
        stage n (shown name)
    | _ -> ()
  in
  List.iteri writes pipeline;
  (match pipeline with
   | Document [ ("$changeStream", _) ] :: _ -> Refused.refuse 167 "$changeStream cannot be used in a view definition"
   | _ -> ());
  ignore (Aggregate.compile pipeline)

let check catalog w ?(shown = Fun.id) root (view : Kind.view) =
  check_stages ~shown root view.pipeline;
  let known = Hashtbl.create 8 in
  (* how many views are above each other from here down; [path] is how it came here, the last first *)
  let rec height path (view : Kind.view) = 1 + List.fold_left (fun n name -> max n (height_of path name)) 0 (view.on :: others view.pipeline)
  and height_of path name =
    if List.mem name path then Refused.refuse 5 "View cycle detected: %s" (String.concat " => " (List.map shown (root :: name :: path)));
    match Hashtbl.find_opt known name with
    | Some n -> n
    | None ->
      let n = match Option.map (Catalog.kind w) (Catalog.existing ~within:w catalog name) with Some (View view) -> height (name :: path) view | _ -> 0 in
      Hashtbl.replace known name n;
      n
  in
  if height [ root ] view > most then Refused.refuse 165 "View depth limit exceeded; maximum depth is %d" most
