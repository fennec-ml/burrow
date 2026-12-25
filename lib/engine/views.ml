open Query

let is_one w c = match Catalog.kind w c with View _ -> true | Ordinary | Capped _ | Clustered _ | Series _ -> false
let most = 20

let below (w : _ Catalog.work) c =
  let rec go n (c : Catalog.collection) stages =
    match Catalog.kind w c with
    | View _ when n >= most -> Refused.refuse 165 "View depth too deep or view cycle detected; maximum depth is %d" most
    | View { on; pipeline } -> go (n + 1) (Catalog.collection w.catalog on) (pipeline @ stages)
    | Ordinary | Capped _ | Clustered _ | Series _ -> (c, stages)
  in
  go 1 c []

let vars (kind : Kind.t) (c : Catalog.collection) vars =
  let vars = Vars.within c.collation vars in
  (match kind with
   | View _ when not (Collation.same vars.collation c.collation) -> Refused.refuse 167 "Cannot override a view's default collation"
   | _ -> ());
  { vars with said = true; meta = Scored.of_records }

let refuse w (c : Catalog.collection) = if is_one w c then Refused.refuse 166 "%s is a view, not a collection" c.name

let refuse_to_observe w (c : Catalog.collection) =
  refuse w c;
  if Catalog.series w c <> None then Refused.refuse 166 "%s is a time series, whose measurements have nothing by which one could be told from another" c.name

(* ---- what there can be ----------------------------------------------------------------------------- *)

let check_others ?of_ w known stages =
  let check name = Option.iter (fun (c : Catalog.collection) -> ignore (vars (Catalog.kind w c) c known)) (Catalog.find w name) in
  List.iter check (Aggregate.others stages);
  let is_series c = Catalog.series w c <> None in
  let own = Option.fold ~none:false ~some:(fun c -> is_series (fst (below w c))) of_ in
  Fusion.check_measured ~own ~is_measured:(fun name -> Option.fold ~none:false ~some:is_series (Catalog.find w name)) stages

let read_from (view : Kind.view) = view.on :: Aggregate.others view.pipeline

let all_read w names =
  let rec add known name =
    if List.mem name known then known
    else
      match Option.map (Catalog.kind w) (Catalog.find w name) with
      | Some (View view) -> List.fold_left add (name :: known) (read_from view)
      | _ -> name :: known
  in
  List.fold_left add [] names

let rec refuse_scores stages =
  let refuse what = Refused.refuse 167 "%s is currently unsupported in a view definition" what in
  let one stage =
    (match stage with Bson.Document [ ("$score", _) ] -> refuse "$score" | _ -> if Fusion.is_one stage then refuse "$rankFusion and $scoreFusion");
    List.iter (fun (_, stages) -> refuse_scores stages) (Aggregate.inside stage)
  in
  List.iter one stages

let check_stages ~shown name pipeline =
  let writes n : Bson.t -> unit = function
    | Document [ (("$out" | "$merge") as stage, _) ] ->
      Refused.refuse 167 "The aggregation stage %s in location %d of the pipeline cannot be used in the view definition of %s because it writes to disk"
        stage n (shown name)
    | _ -> ()
  in
  let compiled () =
    List.iteri writes pipeline;
    let vars = { (Vars.scripted Vars.none) with meta = Scored.lost } in
    match pipeline with
    | Document [ ("$changeStream", _) ] :: _ -> Refused.refuse 167 "$changeStream cannot be used in a view definition"
    (* what a server knows of a collection *)
    | Document [ (("$collStats" | "$indexStats" | "$planCacheStats"), _) ] :: rest -> Aggregate.compile ~vars ~behind:true rest
    | _ -> Aggregate.compile ~vars pipeline
  in
  ignore (Fusion.names ~first:0 pipeline);
  refuse_scores pipeline;
  match compiled () with
  | _ -> ()
  (* what there is beside the documents, and that a $geoNear is not where it can be, is told to whoever reads the view *)
  | exception Refused.Refused ((40218 | 40603), _) -> ()
  | exception Refused.Refused (code, why) when code <> 40324 -> Refused.refuse code "Invalid pipeline for view %s :: caused by :: %s" (shown name) why

(* Views that read from each other have the same collation. *)
let check_collation (w : _ Catalog.work) ~shown root view collation =
  let is_other (c : Catalog.collection) = c.name <> root && not (Collation.same c.collation collation) in
  let refuse_if why reads =
    let refuse (c : Catalog.collection) =
      match Catalog.kind w c with View other when is_other c && reads c.name other -> Refused.refuse 167 "View %s has %s view %s" (shown root) why (shown c.name) | _ -> ()
    in
    List.iter refuse (Catalog.all w.catalog)
  in
  refuse_if "conflicting collation with" (fun name _ -> List.mem name (read_from view));
  refuse_if "a collation that does not match the collation of" (fun _ other -> List.mem root (read_from other))

let check w ?(shown = Fun.id) ?collation root (view : Kind.view) =
  check_stages ~shown root view.pipeline;
  check_collation w ~shown root view collation;
  let known = Hashtbl.create 8 in
  (* how many views are above each other from here down; [path] is how it came here, the last first *)
  let rec height path (view : Kind.view) = 1 + List.fold_left (fun n name -> max n (height_of path name)) 0 (read_from view)
  and height_of path name =
    if List.mem name path then Refused.refuse 5 "View cycle detected: %s" (String.concat " => " (List.map shown (root :: name :: path)));
    match Hashtbl.find_opt known name with
    | Some n -> n
    | None ->
      let n = match Option.map (Catalog.kind w) (Catalog.find w name) with Some (View view) -> height (name :: path) view | _ -> 0 in
      Hashtbl.replace known name n;
      n
  in
  if height [ root ] view > most then Refused.refuse 165 "View depth limit exceeded; maximum depth is %d" most
