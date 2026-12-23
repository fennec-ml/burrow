open Refused
module Table = Fold.Table

type read = string -> Bson.t -> Bson.t Seq.t
type stage = Bson.t Seq.t -> Bson.t Seq.t
type t = stage

let missing = Expr.missing
let everything = Bson.Document []
let run t docs = t docs
let or_null v = if v == missing then Bson.Null else v

(* what needs all of its input, but not before someone asks for the output *)
let all f : stage = fun docs -> fun () -> List.to_seq (f (List.of_seq docs)) ()

let stage_of (s : Bson.t) =
  match s with Document [ (name, spec) ] -> (name, spec) | _ -> refuse 40323 "A pipeline stage specification object must contain exactly one field."

let options name known (spec : Bson.t) =
  match spec with
  | Document d ->
    List.iter (fun (k, _) -> if not (List.mem k known) then refuse 40415 "BSON field '%s.%s' is an unknown field." name k) d;
    (fun k -> Bson.field k d)
  | _ -> refuse 9 "the %s specification must be an object" name

let need name part key = match part key with Some v -> v | None -> refuse 40414 "BSON field '%s.%s' is missing but a required field" name key

let string name key = function
  | Bson.String s when s <> "" -> s
  | _ -> refuse 14 "%s '%s' must be a string that is not empty" name key

let count name ~least code v =
  match Num.to_int64 v with
  | Some n when Int64.compare n (Int64.of_int least) >= 0 -> if n > 0x3fffffffL then max_int else Int64.to_int n
  | _ -> refuse code "invalid argument to %s stage: %s" name (Bson.to_string v)

let limit v = match count "$limit" ~least:0 5107201 v with 0 -> refuse 15958 "the limit must be positive" | n -> n
let skip = count "$skip" ~least:0 5107200

let path name = function
  | Bson.String s when String.length s > 1 && s.[0] = '$' && s.[1] <> '$' -> String.sub s 1 (String.length s - 1)
  | _ -> refuse 28818 "%s needs a path that begins with '$'" name

(* ---- one document to one ----------------------------------------------------- *)

let single ?vars name (spec : Bson.t) =
  match name with
  | "$project" ->
    let p = Projection.project ?vars spec in
    Some (fun d -> Projection.apply p d)
  | "$addFields" | "$set" ->
    let p = Projection.add_fields ?vars spec in
    Some (fun d -> Projection.apply p d)
  | "$unset" ->
    let name = function Bson.String s -> s | _ -> refuse 31120 "$unset specification must be a string or an array containing only string values" in
    let names =
      match spec with
      | String s -> [ s ]
      | Array [] -> refuse 31119 "$unset specification must be a string or an array with at least one field"
      | Array l -> List.map name l
      | _ -> refuse 31002 "$unset specification must be a string or an array"
    in
    let p = Projection.remove names in
    Some (fun d -> Projection.apply p d)
  | "$replaceRoot" | "$replaceWith" ->
    let e = if name = "$replaceWith" then spec else need name (options name [ "newRoot" ] spec) "newRoot" in
    let e = Expr.compile ?vars e in
    Some
      (fun d ->
        match Expr.run e d with
        | Document _ as d -> d
        | v -> refuse 40228 "'newRoot' expression must evaluate to an object, but resulting value was: %s" (Bson.to_string (or_null v)))
  | _ -> None

let update ?(vars = []) stages =
  let stages =
    List.map
      (fun s ->
        let name, spec = stage_of s in
        match single ~vars name spec with Some f -> f | None -> refuse 72 "%s is not allowed to be used within an update" name)
      stages
  in
  fun doc -> List.fold_left (fun d f -> f d) doc stages

(* ---- $unwind ------------------------------------------------------------------- *)

let rec set path v (doc : Bson.t) : Bson.t =
  match (path, doc) with
  | [], _ -> v
  | k :: rest, Document d ->
    let v = set rest v (Option.value ~default:everything (Bson.field k d)) in
    if v == missing then Document (List.remove_assoc k d)
    else if List.mem_assoc k d then Document (List.map (fun ((l, _) as f) -> if l = k then (l, v) else f) d)
    else Document (d @ [ (k, v) ])
  | _, d -> d

let unwind spec : stage =
  let part = match spec with Bson.String _ -> (function "path" -> Some spec | _ -> None) | _ -> options "$unwind" [ "path"; "includeArrayIndex"; "preserveNullAndEmptyArrays" ] spec in
  let name = path "$unwind" (need "$unwind" part "path") in
  let at = String.split_on_char '.' name in
  let index =
    Option.map
      (fun v ->
        let s = string "$unwind" "includeArrayIndex" v in
        if s.[0] = '$' then refuse 28822 "includeArrayIndex option to $unwind stage should not be prefixed with a '$': %s" s;
        String.split_on_char '.' s)
      (part "includeArrayIndex")
  in
  let keep = part "preserveNullAndEmptyArrays" = Some (Bool true) in
  let number i doc = match index with None -> doc | Some path -> set path (match i with Some i -> Int64 (Int64.of_int i) | None -> Null) doc in
  Seq.concat_map (fun doc ->
      match Path.get doc name with
      | Some (Array (_ :: _ as l)) -> Seq.mapi (fun i v -> number (Some i) (set at v doc)) (List.to_seq l)
      | None | Some Null -> if keep then Seq.return (number None doc) else Seq.empty
      | Some (Array []) -> if keep then Seq.return (number None (set at missing doc)) else Seq.empty
      | Some _ -> Seq.return (number None doc))

(* ---- grouping ---------------------------------------------------------------------- *)

type group = { key : Bson.t; runs : Accumulator.run list }

let accumulators ?vars fields =
  List.map
    (fun (name, spec) ->
      if String.contains name '.' then refuse 40235 "The field name '%s' cannot contain '.'" name;
      (name, Accumulator.compile ?vars spec))
    fields

let finish outputs g : Bson.t = Document (("_id", g.key) :: List.map2 (fun (name, _) (r : Accumulator.run) -> (name, r.result ())) outputs g.runs)
let fresh outputs key = { key; runs = List.map (fun (_, make) -> make ()) outputs }
let feed g doc = List.iter (fun (r : Accumulator.run) -> r.step doc) g.runs

let group ?vars (spec : Bson.t) : stage =
  let fields = match spec with Document d -> d | _ -> refuse 15947 "a group's fields must be specified in an object" in
  let id = match List.assoc_opt "_id" fields with Some v -> v | None -> refuse 15955 "a group specification must include an _id" in
  let id : Bson.t =
    match id with
    | Document ((k, _) :: _ as d) when not (Bson.is_operator_key k) -> Document (List.map (fun (k, v) -> (k, Bson.Document [ ("$ifNull", Array [ v; Null ]) ])) d)
    | v -> v
  in
  let id = Expr.compile ?vars id and outputs = accumulators ?vars (List.remove_assoc "_id" fields) in
  fun docs () ->
    let groups = Table.create 64 and order = ref [] in
    Seq.iter
      (fun doc ->
        let key = or_null (Expr.run id doc) in
        let g =
          match Table.find_opt groups key with
          | Some g -> g
          | None ->
            let g = fresh outputs key in
            Table.add groups key g;
            order := g :: !order;
            g
        in
        feed g doc)
      docs;
    Seq.map (finish outputs) (List.to_seq (List.rev !order)) ()

let default_output = Bson.Document [ ("count", Document [ ("$sum", Int 1) ]) ]

let bucket ?vars spec : stage =
  let part = options "$bucket" [ "groupBy"; "boundaries"; "default"; "output" ] spec in
  let by = Expr.compile ?vars (need "$bucket" part "groupBy") in
  let bounds =
    match need "$bucket" part "boundaries" with
    | Array (_ :: _ :: _ as l) -> Array.of_list l
    | _ -> refuse 40192 "The $bucket 'boundaries' field must be an array with at least 2 values"
  in
  Array.iteri
    (fun i b -> if i > 0 && (Bson.compare bounds.(i - 1) b >= 0 || Bson.type_rank bounds.(i - 1) <> Bson.type_rank b) then refuse 40194 "The 'boundaries' option to $bucket must be sorted and of one type")
    bounds;
  let outputs = accumulators ?vars (Bson.fields (Option.value ~default:default_output (part "output"))) in
  let default = part "default" in
  fun docs () ->
    let last = Array.length bounds - 1 in
    let groups = Array.make last None and rest = ref None in
    let into get put key doc =
      let g = match get () with Some g -> g | None -> let g = fresh outputs key in put (Some g); g in
      feed g doc
    in
    Seq.iter
      (fun doc ->
        let v = or_null (Expr.run by doc) in
        if Bson.compare v bounds.(0) >= 0 && Bson.compare v bounds.(last) < 0 then begin
          let rec find lo hi = if hi - lo <= 1 then lo else let mid = (lo + hi) / 2 in if Bson.compare v bounds.(mid) >= 0 then find mid hi else find lo mid in
          let i = find 0 last in
          into (fun () -> groups.(i)) (fun g -> groups.(i) <- g) bounds.(i) doc
        end
        else match default with
          | Some key -> into (fun () -> !rest) (fun g -> rest := g) key doc
          | None -> refuse 7158303 "$bucket could not find a matching bucket for an input, and no default was specified")
      docs;
    List.filter_map Fun.id (Array.to_list groups @ [ !rest ])
    |> List.sort (fun a b -> Bson.compare a.key b.key)
    |> List.to_seq |> Seq.map (finish outputs) |> fun s -> s ()

let bucket_auto ?vars spec =
  let part = options "$bucketAuto" [ "groupBy"; "buckets"; "output"; "granularity" ] spec in
  let by = Expr.compile ?vars (need "$bucketAuto" part "groupBy") in
  let buckets = count "$bucketAuto" ~least:1 40243 (need "$bucketAuto" part "buckets") in
  if part "granularity" <> None then refuse 238 "$bucketAuto 'granularity' is not supported";
  let outputs = accumulators ?vars (Bson.fields (Option.value ~default:default_output (part "output"))) in
  all (fun docs ->
      let sorted = List.stable_sort (fun (a, _) (b, _) -> Bson.compare a b) (List.map (fun d -> (or_null (Expr.run by d), d)) docs) in
      let sorted = Array.of_list sorted in
      let n = Array.length sorted in
      let size = max 1 (int_of_float (Float.round (float_of_int n /. float_of_int buckets))) in
      let key i = fst sorted.(i) in
      let rec go from made =
        if from >= n then []
        else begin
          let upto = ref (if made = buckets - 1 then n else min n (from + size)) in
          while !upto < n && Bson.equal (key !upto) (key (!upto - 1)) do incr upto done;
          let upto = !upto in
          let id = Bson.Document [ ("min", key from); ("max", if upto < n then key upto else key (n - 1)) ] in
          let g = fresh outputs id in
          for i = from to upto - 1 do feed g (snd sorted.(i)) done;
          finish outputs g :: go upto (made + 1)
        end
      in
      go 0 0)

(* ---- the others ------------------------------------------------------------------------- *)

(* every document equally likely *)
let sample n =
  all (fun docs ->
      let a = Array.of_list docs in
      let len = Array.length a in
      List.init (min n len) (fun i ->
          let j = i + int_of_float (Id.random () *. float_of_int (len - i)) in
          let v = a.(j) in
          a.(j) <- a.(i);
          a.(i) <- v;
          v))

let redact ?vars spec : stage =
  let e = Expr.compile ?vars spec in
  let rec document (d : Bson.t) =
    match Expr.run e d with
    | String "KEEP" -> Some d
    | String "PRUNE" -> None
    | String "DESCEND" -> Some (Document (List.filter_map (fun (k, v) -> Option.map (fun v -> (k, v)) (inside v)) (Bson.fields d)))
    | _ -> refuse 17053 "$redact's expression should not return anything aside from the variables $$KEEP, $$DESCEND, and $$PRUNE"
  and inside (v : Bson.t) =
    match v with Document _ -> document v | Array l -> Some (Array (List.filter_map inside l)) | v -> Some v
  in
  Seq.filter_map document

let geo_near spec : stage =
  let part =
    options "$geoNear" [ "near"; "distanceField"; "spherical"; "maxDistance"; "minDistance"; "query"; "distanceMultiplier"; "includeLocs"; "key" ] spec
  in
  let field = String.split_on_char '.' (string "$geoNear" "distanceField" (need "$geoNear" part "distanceField")) in
  let key = string "$geoNear" "key" (need "$geoNear" part "key") in
  let limits = List.filter_map (fun (k, o) -> Option.map (fun v -> (o, v)) (part k)) [ ("maxDistance", "$maxDistance"); ("minDistance", "$minDistance") ] in
  let op = if part "spherical" = Some (Bool true) then "$nearSphere" else "$near" in
  let centre = Geo.centre ~all:limits (op, need "$geoNear" part "near") in
  let query = Matcher.compile (Option.value ~default:everything (part "query")) in
  let times = Option.value ~default:1. (Option.bind (part "distanceMultiplier") Bson.as_float) in
  let place = Option.map (fun v -> String.split_on_char '.' (string "$geoNear" "includeLocs" v)) (part "includeLocs") in
  all (fun docs ->
      List.filter_map
        (fun doc ->
          match Path.get doc key with
          | Some at when Geo.is_in_range centre (Geo.distance centre at) && Matcher.matches query doc -> Some (Geo.distance centre at, at, doc)
          | _ -> None)
        docs
      |> List.stable_sort (fun (a, _, _) (b, _, _) -> Float.compare a b)
      |> List.map (fun (d, at, doc) ->
             let doc = set field (Float (d *. times)) doc in
             match place with None -> doc | Some path -> set path at doc))

(* ---- other collections -------------------------------------------------------------------- *)

(* a batch that doubles, so that a collection without an index is read a few times and not once per document *)
let batches f : stage =
  let rec go size docs () =
    let batch = List.of_seq (Seq.take size docs) in
    if batch = [] then Seq.Nil
    else Seq.append (List.to_seq (f batch)) (if List.compare_length_with batch size < 0 then Seq.empty else go (2 * size) (Seq.drop size docs)) ()
  in
  fun docs -> go 128 (Seq.memoize docs)

let values path doc =
  let l = ref [] in
  Path.keys path doc (fun v -> l := (match v with None -> Bson.Null | Some v when v == Path.empty -> Null | Some v -> v) :: !l);
  !l

let is_pattern = function Bson.Regex _ -> true | _ -> false

(* the documents of [from] by the values they have at a field *)
let index read from field keys =
  let path = Path.parse field in
  let selector = if List.exists is_pattern keys then everything else Bson.Document [ (field, Document [ ("$in", Array keys) ]) ] in
  let table = Table.create 64 in
  Seq.iteri
    (fun i doc ->
      List.iter
        (fun k -> Table.replace table k ((i, doc) :: Option.value ~default:[] (Table.find_opt table k)))
        (List.sort_uniq Bson.compare (values path doc)))
    (read from selector);
  fun keys ->
    List.concat_map (fun k -> Option.value ~default:[] (Table.find_opt table k)) keys
    |> List.sort_uniq (fun (i, _) (j, _) -> Int.compare i j)
    |> List.map snd

let rec compile ?(vars = []) ?(read = fun _ _ -> Seq.empty) ?pace stages : t =
  let rec go = function
    | [] -> []
    | (("$sort" as name), spec) :: rest ->
      (* only the first so many need sorting *)
      let limit =
        match rest with
        | ("$limit", n) :: _ -> Some (limit n)
        | ("$skip", s) :: ("$limit", n) :: _ -> Some (skip s + limit n)
        | _ -> None
      in
      if spec = everything then refuse 15976 "%s stage must have at least one sort key" name;
      let order = Sorter.compile spec in
      let limit = match limit with Some n when n < 0 -> None | l -> l in
      all (Sorter.sort ?limit order) :: go rest
    | (name, spec) :: rest ->
      let s = stage ~vars ~read ?pace name spec in
      s :: go rest
  in
  let compiled = go (List.map stage_of stages) in
  let paced docs = match pace with None -> docs | Some pace -> Seq.map (fun doc -> pace (); doc) docs in
  fun docs -> List.fold_left (fun docs stage -> paced (stage docs)) docs compiled

and stage ~vars ~read ?pace name (spec : Bson.t) : stage =
  match single ~vars name spec with
  | Some f -> Seq.map f
  | None -> (
    match name with
    | "$match" -> (
      match spec with
      | Document _ -> Seq.filter (Matcher.matches (Matcher.compile ~vars spec))
      | _ -> refuse 15959 "the match filter must be an expression in an object")
    | "$limit" -> Seq.take (limit spec)
    | "$skip" -> Seq.drop (skip spec)
    | "$count" ->
      let field = match spec with String s when s <> "" && s.[0] <> '$' && not (String.contains s '.') -> s | _ -> refuse 40157 "the count field must be a name" in
      fun docs () ->
        let n = Seq.length docs in
        (if n = 0 then Seq.empty else Seq.return (Bson.Document [ (field, Num.of_int64 (Int64.of_int n)) ])) ()
    | "$unwind" -> unwind spec
    | "$group" -> group ~vars spec
    | "$sortByCount" ->
      (match spec with
       | String s when String.length s > 1 && s.[0] = '$' -> ()
       | Document [ (op, _) ] when Bson.is_operator_key op -> ()
       | _ -> refuse 40149 "the sortByCount field must be defined as a $-prefixed path or an expression");
      let grouped = group ~vars (Document [ ("_id", spec); ("count", Document [ ("$sum", Int 1) ]) ]) in
      let order = Sorter.compile (Document [ ("count", Int (-1)) ]) in
      fun docs -> all (Sorter.sort order) (grouped docs)
    | "$bucket" -> bucket ~vars spec
    | "$bucketAuto" -> bucket_auto ~vars spec
    | "$sample" -> sample (count "$sample" ~least:1 28747 (need "$sample" (options "$sample" [ "size" ] spec) "size"))
    | "$redact" -> redact ~vars spec
    | "$geoNear" -> geo_near spec
    | "$setWindowFields" -> all (Window.fields ~vars spec)
    | "$densify" -> all (Window.densify spec)
    | "$fill" -> all (Window.fill ~vars spec)
    | "$documents" ->
      let e = Expr.compile ~vars spec in
      fun _ () -> ( match Expr.run e everything with Array l -> List.to_seq l () | _ -> refuse 5858203 "$documents needs an array")
    | "$facet" ->
      let parts =
        List.map
          (function name, Bson.Array stages -> (name, compile ~vars ~read ?pace stages) | name, _ -> refuse 40169 "arguments to $facet must be arrays, %s is not" name)
          (match spec with Document (_ :: _ as d) -> d | _ -> refuse 40169 "the $facet specification must be a non-empty object")
      in
      fun docs () ->
        let docs = List.of_seq docs in
        Seq.return (Bson.Document (List.map (fun (name, t) -> (name, Bson.Array (List.of_seq (t (List.to_seq docs))))) parts)) ()
    | "$unionWith" ->
      let from, stages =
        match spec with
        | String s -> (s, [])
        | _ ->
          let part = options name [ "coll"; "pipeline" ] spec in
          (string name "coll" (need name part "coll"), pipeline name part)
      in
      let other = nested ~vars ~read ?pace from stages in
      fun docs -> Seq.append docs (fun () -> other () ())
    | "$lookup" -> lookup ~vars ~read ?pace spec
    | "$graphLookup" -> graph ~vars ~read spec
    | "$out" | "$merge" -> refuse 40601 "%s can only be the final stage in the pipeline" name
    | _ -> refuse 40324 "Unrecognized pipeline stage name: '%s'" name)

and pipeline name part =
  match part "pipeline" with None -> [] | Some (Bson.Array l) -> l | Some _ -> refuse 14 "%s 'pipeline' must be an array" name

(* a pipeline over another collection, to be run again and again *)
and nested ~vars ~read ?pace from stages =
  let selector, rest =
    match stages with
    | Bson.Document [ ("$match", s) ] :: rest when (match Matcher.compile s with _ -> true | exception Refused _ -> false) -> (s, rest)
    | _ -> (everything, stages)
  in
  let t = compile ~vars ~read ?pace rest in
  fun () -> t (read from selector)

and lookup ~vars ~read ?pace spec : stage =
  let part = options "$lookup" [ "from"; "localField"; "foreignField"; "as"; "let"; "pipeline" ] spec in
  let into = String.split_on_char '.' (string "$lookup" "as" (need "$lookup" part "as")) in
  let from = match part "from" with Some v -> string "$lookup" "from" v | None -> "" in
  let stages = pipeline "$lookup" part in
  let lets = List.map (fun (name, e) -> (name, Expr.compile ~vars e, ref Bson.Null)) (Bson.fields (Option.value ~default:everything (part "let"))) in
  let vars = List.map (fun (name, _, cell) -> (name, cell)) lets @ vars in
  let bind doc = List.iter (fun (_, e, cell) -> cell := Expr.run e doc) lets in
  let put doc l = set into (Bson.Array l) doc in
  match (part "localField", part "foreignField") with
  | Some local, Some foreign ->
    let local = Path.parse (string "$lookup" "localField" local) and foreign = string "$lookup" "foreignField" foreign in
    let rest = if stages = [] then None else Some (compile ~vars ~read ?pace stages) in
    batches (fun docs ->
        let keyed = List.map (fun d -> (d, values local d)) docs in
        let find = index read from foreign (List.sort_uniq Bson.compare (List.concat_map snd keyed)) in
        List.map
          (fun (doc, keys) ->
            let found = find keys in
            put doc
              (match rest with
               | None -> found
               | Some t -> bind doc; List.of_seq (t (List.to_seq found))))
          keyed)
  | None, None ->
    if stages = [] then refuse 9 "$lookup requires either 'pipeline' or both 'localField' and 'foreignField' to be specified";
    if from = "" && not (match stages with Document [ ("$documents", _) ] :: _ -> true | _ -> false) then refuse 9 "$lookup needs 'from'";
    let selector, rest =
      match stages with
      | Document [ ("$match", s) ] :: rest when (match Matcher.compile s with _ -> true | exception Refused _ -> false) -> (s, rest)
      | _ -> (everything, stages)
    in
    let t = compile ~vars ~read ?pace rest in
    fun docs ->
      (* read once, for every document *)
      let foreign = lazy (List.of_seq (read from selector)) in
      let same = lazy (List.of_seq (t (List.to_seq (Lazy.force foreign)))) in
      Seq.map (fun doc -> put doc (if lets = [] && vars = [] then Lazy.force same else (bind doc; List.of_seq (t (List.to_seq (Lazy.force foreign)))))) docs
  | _ -> refuse 9 "$lookup requires both or neither of 'localField' and 'foreignField' to be specified"

and graph ~vars ~read spec : stage =
  let name = "$graphLookup" in
  let part = options name [ "from"; "startWith"; "connectFromField"; "connectToField"; "as"; "maxDepth"; "depthField"; "restrictSearchWithMatch" ] spec in
  let text key = string name key (need name part key) in
  let from = text "from" and out = Path.parse (text "connectFromField") and into = text "connectToField" in
  let start = Expr.compile ~vars (need name part "startWith") and as_ = String.split_on_char '.' (text "as") in
  let depth = Option.map (count name ~least:0 40100) (part "maxDepth") in
  let field = Option.map (fun v -> String.split_on_char '.' (string name "depthField" v)) (part "depthField") in
  let also = Option.value ~default:everything (part "restrictSearchWithMatch") in
  ignore (Matcher.compile also);
  let read from selector = read from (if also = everything then selector else Document [ ("$and", Array [ selector; also ]) ]) in
  Seq.map (fun doc ->
      let seen = Table.create 16 and asked = Table.create 16 and found = ref [] in
      let rec go level keys =
        let keys = List.filter (fun k -> (not (Table.mem asked k)) && (Table.add asked k (); true)) keys in
        if keys <> [] && Option.fold ~none:true ~some:(fun d -> level <= d) depth then begin
          let next =
            List.filter
              (fun d ->
                let id = Option.value ~default:d (Bson.get d "_id") in
                (not (Table.mem seen id)) && (Table.add seen id (); true))
              (index read from into keys keys)
          in
          List.iter (fun d -> found := (match field with None -> d | Some f -> set f (Int64 (Int64.of_int level)) d) :: !found) next;
          go (level + 1) (List.concat_map (values out) next)
        end
      in
      go 0 (match Expr.run start doc with Array l -> l | v -> [ or_null v ]);
      set as_ (Array (List.rev !found)) doc)

(* ---- for an engine --------------------------------------------------------------------------- *)

type head = { selector : Bson.t; sort : Bson.t; skip : int; limit : int option; rest : Bson.t list }

let fields stages =
  let ( let* ) = Option.bind in
  let also names more = List.fold_left (fun names n -> if List.mem n names then names else n :: names) names more in
  let rec go names = function
    | [] -> None
    | stage :: rest ->
      let name, spec = stage_of stage in
      let keys = List.map (fun (k, _) -> Path.top k) (Bson.fields spec) in
      let reads () = Option.map (also names) (Expr.fields spec) in
      (match name with
       | "$match" -> let* more = Matcher.(fields (compile spec)) in go (also names more) rest
       | "$limit" | "$skip" | "$sample" | "$unset" -> go names rest
       | "$sort" -> go (also names keys) rest
       | "$unwind" | "$addFields" | "$set" -> let* names = reads () in go (also names keys) rest
       (* after these there are other documents *)
       | "$count" -> Some names
       | "$group" | "$sortByCount" | "$bucket" | "$bucketAuto" | "$replaceRoot" | "$replaceWith" -> reads ()
       | "$project" ->
         let* names = reads () in
         let left_out = Projection.(shows (project spec) "\000") in
         if left_out then go names rest else Some ("_id" :: also names keys)
       | _ -> None)
  in
  go [] stages

let split stages =
  let rec go h stage stages =
    let continue_ h stage' = go h stage' (List.tl stages) in
    match stages with
    | Bson.Document [ ("$match", (Document _ as s)) ] :: _ when stage = 0 ->
      continue_ { h with selector = (if h.selector = everything then s else Document [ ("$and", Array [ h.selector; s ]) ]) } 0
    | Document [ ("$sort", (Document (_ :: _) as sort)) ] :: _ when stage = 0 -> continue_ { h with sort } 1
    | Document [ ("$skip", n) ] :: _ when stage <= 1 -> continue_ { h with skip = skip n } 2
    | Document [ ("$limit", n) ] :: _ when stage <= 2 -> continue_ { h with limit = Some (limit n) } 3
    | rest -> { h with rest }
  in
  go { selector = everything; sort = everything; skip = 0; limit = None; rest = [] } 0 stages
