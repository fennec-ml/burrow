open Refused
open Options

(* ---- one document for each ------------------------------------------------------------------- *)

type change = { apply : Bson.t -> Bson.t; keeps : string -> bool; reads : string list option; copied : Projection.t option }

(* [spec] says what is computed. What changes something inside of a field needs that one. *)
let fields ?(spec = Bson.Null) p ~changed =
  let reads =
    match Projection.paths p with None when Projection.keeps p "" -> Option.map (List.append (Path.tops changed)) (Expr.paths spec) | reads -> reads
  in
  { apply = Projection.apply p; keeps = Projection.keeps p; reads; copied = (if Projection.copies p then Some p else None) }

let inside = List.filter (fun path -> String.contains path '.')

let root ?vars ?late e =
  let value = Expr.compile ?vars ?late e in
  let apply doc =
    match Expr.run value doc with
    | Document _ as doc -> doc
    | v -> refuse 40228 "'newRoot' expression must evaluate to an object, but resulting value was: %s" (Bson.brief (Fold.or_null v))
  in
  { apply; keeps = Fun.const false; reads = Expr.paths e; copied = None }

let unset : Bson.t -> string list = function
  | String name -> [ name ]
  | Array [] -> refuse 31119 "$unset specification must be a string or an array with at least one field"
  | Array l -> List.map (function Bson.String name -> name | _ -> refuse 31120 "$unset specification must be a string or an array containing only string values") l
  | _ -> refuse 31002 "$unset specification must be a string or an array"

(* What is made of a document has its score. *)
let scored (vars : Vars.t) change =
  if vars.meta <> Scores then change
  else { change with apply = (fun doc -> Scored.carry doc (change.apply doc)); keeps = (fun name -> name == Scored.field || change.keeps name) }

let change ?(vars = Vars.none) ?late name spec =
  let names spec = List.map fst (Bson.fields spec) in
  match name with
  | "$project" -> Some (scored vars (fields ~spec (Projection.project ~vars ?late spec) ~changed:(inside (names spec))))
  (* a field that is there keeps its place *)
  | "$addFields" | "$set" -> Some (fields ~spec (Projection.add_fields ~stage:name ~vars ?late spec) ~changed:(names spec))
  | "$unset" -> let paths = unset spec in Some (fields (Projection.remove paths) ~changed:(inside paths))
  | "$replaceRoot" -> Some (scored vars (root ~vars ?late (need any (read name [ "newRoot" ] spec ~wrong:40229) "newRoot")))
  | "$replaceWith" -> Some (scored vars (root ~vars ?late spec))
  | _ -> None

let names =
  [ "$match"; "$project"; "$addFields"; "$set"; "$unset"; "$replaceRoot"; "$replaceWith"; "$sort"; "$skip"; "$limit"; "$sample"; "$count"; "$group"; "$sortByCount";
    "$bucket"; "$bucketAuto"; "$unwind"; "$redact"; "$lookup"; "$graphLookup"; "$unionWith"; "$facet"; "$setWindowFields"; "$fill"; "$densify"; "$geoNear";
    "$documents"; "$out"; "$merge"; "$collStats"; "$indexStats"; "$planCacheStats"; "$currentOp"; "$listSessions"; "$listLocalSessions"; "$queryStats";
    "$querySettings"; "$changeStream"; "$changeStreamSplitLargeEvent"; "$search"; "$searchMeta"; "$vectorSearch"; "$listSearchIndexes" ]

let of_spec : Bson.t -> string * Bson.t = function
  | Document [ ((name, _) as stage) ] -> if List.mem name names then stage else refuse 40324 "Unrecognized pipeline stage name: '%s'" name
  | Document _ -> refuse 40323 "A pipeline stage specification object must contain exactly one field."
  | _ -> refuse 14 "Each element of the 'pipeline' array must be an object"

let check_length stages = if List.compare_length_with stages 1000 > 0 then refuse 7749501 "Pipeline length must be no longer than 1000 stages."

(* ---- more of them, or fewer --------------------------------------------------------------------- *)

let unwind (spec : Bson.t) : Flow.stage =
  let name = "$unwind" in
  let o =
    match spec with
    | String _ -> read name [ "path" ] (Document [ ("path", spec) ])
    | Document _ -> read name [ "path"; "includeArrayIndex"; "preserveNullAndEmptyArrays" ] spec ~unknown:28811
    | _ -> refuse 15981 "expected either a string or an object as specification for $unwind stage, got %s" (Schema.type_name spec)
  in
  let path =
    match string ~wrong:28808 o "path" with
    | None | Some "" -> refuse 28812 "no path specified to $unwind stage"
    | Some path when path.[0] <> '$' -> refuse 28818 "path option to $unwind stage should be prefixed with a '$': %s" path
    | Some path -> String.sub path 1 (String.length path - 1)
  in
  let names = Path.names path in
  let index =
    match string ~wrong:28810 o "includeArrayIndex" with
    | None -> None
    | Some "" -> refuse 28810 "expected a non-empty string for the includeArrayIndex option to $unwind stage"
    | Some index when index.[0] = '$' -> refuse 28822 "includeArrayIndex option to $unwind stage should not be prefixed with a '$': %s" index
    | Some index -> Some (Path.names index)
  in
  let keep = bool ~wrong:28809 o "preserveNullAndEmptyArrays" = Some true in
  let found = Path.(find (parse path)) and remove = Projection.(apply (remove [ path ])) in
  let numbered i doc = match index with None -> doc | Some index -> Path.put index i doc in
  (* the number can come to where the empty array was *)
  let without_array doc =
    let doc = numbered Null (Path.put names Fold.missing doc) in
    match found doc with Some v when v == Fold.missing -> remove doc | _ -> doc
  in
  let each doc (out : Flow.sink) =
    let rec go i = function
      | [] -> true
      | v :: rest -> out.push (numbered (Int64 (Int64.of_int i)) (Path.put names v doc)) && go (i + 1) rest
    in
    go 0
  in
  fun out ->
    let push doc =
      match found doc with
      | Some (Array (_ :: _ as l)) -> each doc out l
      | Some (Array []) -> (not keep) || out.push (without_array doc)
      | None | Some Null -> (not keep) || out.push (numbered Null doc)
      | Some _ -> out.push (numbered Null doc)
    in
    { out with push }

(* What the expression says of each document inside of a document. For it that one is the current one, the root stays. The score is there if it was [asked]
   for before. *)
let redact ?(vars = Vars.none) ?(asked = false) e : Flow.stage =
  let root = ref Bson.Null and whole = ref Bson.Null in
  let constant name = (name, ref (Bson.String (String.lowercase_ascii name))) in
  let decide = Expr.compile ~vars:(Vars.and_ [ ("ROOT", root); constant "KEEP"; constant "PRUNE"; constant "DESCEND" ] vars) e in
  let rec visible (v : Bson.t) =
    Pace.step ();
    match v with
    | Document fields -> (
      match Expr.run decide (Scored.carry !whole v) with
      | String "keep" -> Some v
      | String "prune" -> None
      | String "descend" -> Some (Document (List.filter_map (fun (name, v) -> Option.map (fun v -> (name, v)) (visible v)) fields))
      | _ -> refuse 17053 "$redact's expression should not return anything aside from the variables $$KEEP, $$DESCEND, and $$PRUNE")
    | Array l -> Some (Array (List.filter_map visible l))
    | v -> Some v
  in
  Flow.filter_map (fun doc -> root := Scored.bare doc; whole := (if asked then doc else !root); visible !whole)

(* The first so many in the order of what each is worth, or all of them. *)
let first ?(prefix = Fun.const 0) compare worth most : Flow.stage =
  Flow.gather (fun () ->
      let best = Best.make ~prefix:(fun (a, _) -> prefix a) (Option.value ~default:max_int most) (fun (a, _) (b, _) -> compare a b) in
      { add = (fun doc -> Best.add best (worth doc, doc)); result = (fun () -> Seq.map snd (List.to_seq (Best.list best))) })

let sort ?vars spec =
  if spec = Bson.Document [] then refuse 15976 "$sort stage must have at least one sort key";
  let order = Sorter.compile ?vars spec in
  (List.map fst (Sorter.fields order), first ~prefix:(Sorter.prefix order) (Sorter.compare_keys order) (Sorter.key order))

(* an order made by chance *)
let sample spec =
  let size = need ~missing:28749 (number ~wrong:28746) (read "$sample" [ "size" ] spec ~wrong:28745 ~unknown:28748) "size" in
  let most =
    match Num.to_long size with
    | Some n when Int64.compare n 0L > 0 -> Some (Num.clamp n)
    | None when Bson.compare size (Int 0) > 0 -> None
    | _ -> refuse 28747 "size argument to $sample must be a positive integer, not %s" (Bson.to_string size)
  in
  first Float.compare (fun _ -> Id.random ()) most

let count (spec : Bson.t) : Flow.stage =
  let name =
    match spec with
    | String "" -> refuse 40157 "the count field must be a non-empty string"
    | String "_id" -> refuse 9039800 "the count field cannot be '_id'"
    | String name when name.[0] = '$' -> refuse 40158 "the count field cannot be a $-prefixed path"
    | String name when String.contains name '\000' -> refuse 40159 "the count field cannot contain a null byte"
    | String name when String.contains name '.' -> refuse 40160 "the count field cannot contain '.'"
    | String name -> name
    | _ -> refuse 40156 "the count field must be a non-empty string"
  in
  Flow.gather (fun () ->
      let n = ref 0 in
      let result () = if !n = 0 then Seq.empty else Seq.return (Bson.Document [ (name, Num.of_int64 (Int64.of_int !n)) ]) in
      { add = (fun _ -> incr n); result })

(* ---- updates --------------------------------------------------------------------------------------------- *)

(* As with an aggregation, the names of all come first and then what each is given; what is not for updates comes last. *)
let update ?(vars = Vars.none) stages =
  check_length stages;
  let vars = Expr.at_one_time { vars with meta = Missing } in
  let read (name, spec) =
    match name with
    | "$set" | "$addFields" -> `Sets [ Projection.add_fields ~stage:name ~vars ~late:true spec ]
    | _ -> `Other (name, change ~vars ~late:true name spec)
  in
  let join stage rest = match (stage, rest) with `Sets a, `Sets b :: rest -> `Sets (a @ b) :: rest | _ -> stage :: rest in
  let apply = function
    | `Sets l -> Projection.in_turn l
    | `Other (_, Some change) -> change.apply
    | `Other (name, None) -> refuse 72 "%s is not allowed to be used within an update" name
  in
  let changes = List.map apply (List.fold_right join (List.map read (List.map of_spec stages)) []) in
  fun doc -> List.fold_left (fun doc change -> change doc) doc changes
