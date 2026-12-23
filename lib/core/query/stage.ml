open Refused
open Options

(* ---- one document for each ------------------------------------------------------------------- *)

type change = { apply : Bson.t -> Bson.t; keeps : string -> bool; reads : string list option }

let fields spec p =
  let named = List.map (fun (name, _) -> Path.top name) (Bson.fields spec) in
  let reads = match Projection.fields p with None when Projection.keeps p "" -> Option.map (List.append named) (Expr.fields spec) | reads -> reads in
  { apply = Projection.apply p; keeps = Projection.keeps p; reads }

let root ?vars e =
  let value = Expr.compile ?vars e in
  let apply doc =
    match Expr.run value doc with
    | Document _ as doc -> doc
    | v -> refuse 40228 "'newRoot' expression must evaluate to an object, but resulting value was: %s" (Bson.to_string (Fold.or_null v))
  in
  { apply; keeps = Fun.const false; reads = Expr.fields e }

let unset : Bson.t -> string list = function
  | String name -> [ name ]
  | Array [] -> refuse 31119 "$unset specification must be a string or an array with at least one field"
  | Array l -> List.map (function Bson.String name -> name | _ -> refuse 31120 "$unset specification must be an array of strings") l
  | _ -> refuse 31002 "$unset specification must be a string or an array"

let change ?vars name spec =
  match name with
  | "$project" -> Some (fields spec (Projection.project ?vars spec))
  | "$addFields" | "$set" -> Some (fields spec (Projection.add_fields ?vars spec))
  | "$unset" -> Some (fields spec (Projection.remove (unset spec)))
  | "$replaceRoot" -> Some (root ?vars (need any (read name [ "newRoot" ] spec ~wrong:40229) "newRoot"))
  | "$replaceWith" -> Some (root ?vars spec)
  | _ -> None

let names =
  [ "$match"; "$project"; "$addFields"; "$set"; "$unset"; "$replaceRoot"; "$replaceWith"; "$sort"; "$skip"; "$limit"; "$sample"; "$count"; "$group"; "$sortByCount";
    "$bucket"; "$bucketAuto"; "$unwind"; "$redact"; "$lookup"; "$graphLookup"; "$unionWith"; "$facet"; "$setWindowFields"; "$fill"; "$densify"; "$geoNear";
    "$documents"; "$out"; "$merge"; "$collStats"; "$indexStats"; "$planCacheStats"; "$currentOp"; "$listSessions"; "$listLocalSessions"; "$queryStats";
    "$querySettings"; "$changeStream"; "$search"; "$searchMeta"; "$vectorSearch"; "$listSearchIndexes" ]

let of_spec : Bson.t -> string * Bson.t = function
  | Document [ ((name, _) as stage) ] -> if List.mem name names then stage else refuse 40324 "Unrecognized pipeline stage name: '%s'" name
  | Document _ -> refuse 40323 "A pipeline stage specification object must contain exactly one field."
  | _ -> refuse 14 "Each element of the 'pipeline' array must be an object"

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

(* What the expression says of each document inside of a document. For it that one is the current one, the root stays. *)
let redact ?(vars = []) e : Flow.stage =
  let root = ref Bson.Null in
  let constant name = (name, ref (Bson.String (String.lowercase_ascii name))) in
  let decide = Expr.compile ~vars:(("ROOT", root) :: constant "KEEP" :: constant "PRUNE" :: constant "DESCEND" :: vars) e in
  let rec visible (v : Bson.t) =
    match v with
    | Document fields -> (
      match Expr.run decide v with
      | String "keep" -> Some v
      | String "prune" -> None
      | String "descend" -> Some (Document (List.filter_map (fun (name, v) -> Option.map (fun v -> (name, v)) (visible v)) fields))
      | _ -> refuse 17053 "$redact's expression should not return anything aside from the variables $$KEEP, $$DESCEND, and $$PRUNE")
    | Array l -> Some (Array (List.filter_map visible l))
    | v -> Some v
  in
  Flow.filter_map (fun doc -> root := doc; visible doc)

(* The first so many in the order of what each is worth, or all of them. *)
let first most compare worth : Flow.stage =
  Flow.gather (fun () ->
      let best = Best.make (Option.value ~default:max_int most) (fun (a, _) (b, _) -> compare a b) in
      { add = (fun doc -> Best.add best (worth doc, doc)); result = (fun () -> Seq.map snd (List.to_seq (Best.list best))) })

let sort spec =
  if spec = Bson.Document [] then refuse 15976 "$sort stage must have at least one sort key";
  let order = Sorter.compile spec in
  (List.map fst (Sorter.fields order), fun most -> first most (Sorter.compare_keys order) (Sorter.key order))

(* an order made by chance *)
let sample spec =
  let size = need ~missing:28749 (number ~wrong:28746) (read "$sample" [ "size" ] spec ~wrong:28745 ~unknown:28748) "size" in
  let most =
    match Num.to_long size with
    | Some n when Int64.compare n 0L > 0 -> Some (Num.clamp n)
    | None when Bson.compare size (Int 0) > 0 -> None
    | _ -> refuse 28747 "size argument to $sample must be a positive integer, not %s" (Bson.to_string size)
  in
  first most Float.compare (fun _ -> Id.random ())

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

(* ---- $geoNear ---------------------------------------------------------------------------------------- *)

(* The field of the only index for places. *)
let place (indexes : Key.spec list) =
  let fields kind = List.concat_map (fun (i : Key.spec) -> List.filter (fun (_, v) -> v = Bson.String kind) (Bson.fields i.keys)) indexes in
  match (fields "2d", fields "2dsphere") with
  | [ (name, _) ], _ | [], [ (name, _) ] -> name
  | [], [] -> refuse 27 "$geoNear requires a 2d or 2dsphere index, but none were found"
  | _ -> refuse 27 "There is more than one 2d or 2dsphere index; unsure which to use for $geoNear"

let geo_near ?vars ?(indexes = []) spec =
  let name = "$geoNear" in
  let retired = [ ("limit", 50858); ("num", 50857); ("start", 50856) ] in
  List.iter (fun (option, code) -> if Bson.get spec option <> None then refuse code "%s no longer supports the '%s' parameter" name option) retired;
  let known = [ "near"; "distanceField"; "spherical"; "maxDistance"; "minDistance"; "query"; "distanceMultiplier"; "includeLocs"; "key" ] in
  let o = read name known spec ~wrong:10065 ~unknown:2 in
  let constant e = constant ?vars 5860402 e in
  let near =
    match constant (need ~missing:5860400 any o "near") with
    | (Document _ | Array _) as near -> near
    | _ -> refuse 5860401 "$geoNear requires near argument to be a GeoJSON object or a legacy point(array)"
  in
  let bound option =
    let check v = if Num.is_number v then ("$" ^ option, v) else refuse 14 "%s must be a number" option in
    Option.map (fun e -> check (constant e)) (any o option)
  in
  let is_spherical = Option.fold ~none:false ~some:Expr.truthy (any o "spherical") in
  let centre = Geo.centre ~all:(List.filter_map bound [ "minDistance"; "maxDistance" ]) ((if is_spherical then "$nearSphere" else "$near"), near) in
  let times =
    match Option.bind (number o "distanceMultiplier") Bson.as_float with
    | None -> 1.
    | Some f when f >= 0. -> f
    | Some _ -> refuse 2 "distanceMultiplier must be nonnegative"
  in
  let distance_field = path ~wrong:16606 o "distanceField" and place_field = path ~wrong:16607 o "includeLocs" in
  let key = string o "key" in
  if key = Some "" then refuse 2 "$geoNear parameter 'key' cannot be the empty string";
  Option.iter (fun key -> ignore (Path.names key)) key;
  let set field v doc = match field with None -> doc | Some names -> Path.put names v doc in
  let sorted limit =
    let at = Path.parse (match key with Some key -> key | None -> place indexes) in
    Flow.gather (fun () ->
        let found = Best.make (Option.value ~default:max_int limit) (fun (a, _, _) (b, _, _) -> Float.compare a b) in
        let add doc = let d, place = Geo.nearest centre at doc in if Geo.is_in_range centre d then Best.add found (d, place, doc) in
        let result () = Seq.map (fun (d, place, doc) -> set place_field place (set distance_field (Float (d *. times)) doc)) (List.to_seq (Best.list found)) in
        { Flow.add; result })
  in
  let query = Option.value ~default:(Bson.Document []) (document o "query") in
  ignore (selector ?vars query);
  (query, sorted)

(* ---- updates --------------------------------------------------------------------------------------------- *)

(* As with an aggregation, the names of all come first and then what each is given; what is not for updates comes last. *)
let update ?vars stages =
  let read (name, spec) =
    match name with
    | "$set" | "$addFields" -> `Sets [ Projection.add_fields ?vars spec ]
    | _ -> `Other (name, change ?vars name spec)
  in
  let join stage rest = match (stage, rest) with `Sets a, `Sets b :: rest -> `Sets (a @ b) :: rest | _ -> stage :: rest in
  let apply = function
    | `Sets l -> Projection.in_turn l
    | `Other (_, Some change) -> change.apply
    | `Other (name, None) -> refuse 72 "%s is not allowed to be used within an update" name
  in
  let changes = List.map apply (List.fold_right join (List.map read (List.map of_spec stages)) []) in
  fun doc -> List.fold_left (fun doc change -> change doc) doc changes
