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

let vars (kind : Kind.t) (c : Catalog.collection) vars =
  let vars = Vars.within c.collation vars in
  (match kind with
   | View _ when not (Collation.same vars.collation c.collation) -> Refused.refuse 167 "Cannot override a view's default collation"
   | _ -> ());
  { vars with said = true }

let refuse w (c : Catalog.collection) = if is_one w c then Refused.refuse 166 "%s is a view, not a collection" c.name

let refuse_to_observe w (c : Catalog.collection) =
  refuse w c;
  if Catalog.series w c <> None then Refused.refuse 166 "%s is a time series, whose measurements have nothing by which one could be told from another" c.name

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

let read_from (view : Kind.view) = view.on :: others view.pipeline

let all_read catalog w names =
  let rec add known name =
    if List.mem name known then known
    else
      match Option.map (Catalog.kind w) (Catalog.existing ~within:w catalog name) with
      | Some (View view) -> List.fold_left add (name :: known) (read_from view)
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
  let compiled () =
    List.iteri writes pipeline;
    (match pipeline with
     | Document [ ("$changeStream", _) ] :: _ -> Refused.refuse 167 "$changeStream cannot be used in a view definition"
     | _ -> ());
    Aggregate.compile pipeline
  in
  match compiled () with
  | _ -> ()
  | exception Refused.Refused (code, why) when code <> 40324 -> Refused.refuse code "Invalid pipeline for view %s :: caused by :: %s" (shown name) why

(* Views that read from each other have the same collation. *)
let check_collation catalog w ~shown root view collation =
  let is_other (c : Catalog.collection) = c.name <> root && not (Collation.same c.collation collation) in
  let refuse_if why reads =
    let refuse (c : Catalog.collection) =
      match Catalog.kind w c with View other when is_other c && reads c.name other -> Refused.refuse 167 "View %s has %s view %s" (shown root) why (shown c.name) | _ -> ()
    in
    List.iter refuse (Catalog.all catalog)
  in
  refuse_if "conflicting collation with" (fun name _ -> List.mem name (read_from view));
  refuse_if "a collation that does not match the collation of" (fun _ other -> List.mem root (read_from other))

let check catalog w ?(shown = Fun.id) ?collation root (view : Kind.view) =
  check_stages ~shown root view.pipeline;
  check_collation catalog w ~shown root view collation;
  let known = Hashtbl.create 8 in
  (* how many views are above each other from here down; [path] is how it came here, the last first *)
  let rec height path (view : Kind.view) = 1 + List.fold_left (fun n name -> max n (height_of path name)) 0 (read_from view)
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
