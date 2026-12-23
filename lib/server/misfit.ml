open Query

let empty = Bson.Document []
let matches selector doc = Matcher.matches (Matcher.compile selector) doc
let because why = ("reason", Bson.str why)
let numbered l = List.mapi (fun i x -> (i, x)) l
let entry name (index, details) = Bson.doc [ ("index", Int index); (name, details) ]

(* ---- a schema ------------------------------------------------------------------------------------------- *)

(* whether a value alone meets some of the rules *)
let meets rules v = matches (Bson.doc [ ("$jsonSchema", Bson.doc [ ("properties", Bson.doc [ ("v", Bson.Document rules) ]) ]) ]) (Bson.doc [ ("v", v) ])

let order =
  [ "bsonType"; "type"; "enum"; "multipleOf"; "maximum"; "minimum"; "pattern"; "maxLength"; "minLength"; "allOf"; "anyOf"; "oneOf"; "not"; "minItems";
    "maxItems"; "uniqueItems"; "items"; "additionalItems"; "minProperties"; "maxProperties"; "properties"; "patternProperties"; "additionalProperties";
    "dependencies"; "required" ]

let texts l = Bson.Array (List.map Bson.str l)
let names = function Bson.Array l -> List.filter_map (function Bson.String s -> Some s | _ -> None) l | _ -> []
let items = function Bson.Array l -> l | _ -> []
let lacking wanted v = List.filter (fun name -> Bson.get v name = None) wanted

let rec duplicate = function [] -> Bson.Null | v :: rest -> if List.exists (Bson.equal v) rest then v else duplicate rest

let rec schema s v : Bson.t list =
  let rule name =
    match Bson.get s name with
    | None -> None
    | Some arg ->
      let beside = match name with "minimum" -> [ "exclusiveMinimum" ] | "maximum" -> [ "exclusiveMaximum" ] | "additionalProperties" -> [ "properties"; "patternProperties" ] | "additionalItems" -> [ "items" ] | _ -> [] in
      let given names = List.filter_map (fun name -> Option.map (fun v -> (name, v)) (Bson.get s name)) names in
      let rules = (name, arg) :: given beside in
      if meets rules v then None else Some (broken s name arg v ~specified:(if List.mem name [ "minimum"; "maximum" ] then rules else [ (name, arg) ]))
  in
  List.filter_map rule order

and broken s name arg v ~specified =
  let elements = items v and n = List.length in
  let say fields = Bson.Document (("operatorName", Bson.str name) :: fields) in
  let of_value ?(more = []) why = say ([ ("specifiedAs", Bson.Document specified); because why; ("consideredValue", v) ] @ more) in
  let length = ("numberOfItems", Bson.Int (n elements)) in
  let each sub l = List.filter_map (fun (i, s) -> match sub s with [] -> None | l -> Some (entry "details" (i, Bson.Array l))) (numbered l) in
  match name with
  | "bsonType" | "type" -> of_value "type did not match" ~more:[ ("consideredType", Bson.str (Schema.type_name v)) ]
  | "enum" -> of_value "value was not found in enum"
  | "multipleOf" -> of_value "considered value is not a multiple of the specified value"
  | "minimum" | "maximum" -> of_value "comparison failed"
  | "pattern" -> of_value "regular expression did not match"
  | "minLength" | "maxLength" -> of_value "specified string length was not satisfied"
  | "minItems" | "maxItems" -> of_value "array did not match specified length" ~more:[ length ]
  | "uniqueItems" -> of_value "found a duplicate item" ~more:[ ("duplicatedValue", duplicate elements) ]
  | "allOf" | "anyOf" -> say [ ("schemasNotSatisfied", Array (each (fun s -> schema s v) (items arg))) ]
  | "oneOf" -> (
    let matching = List.filter_map (fun (i, s) -> if schema s v = [] then Some (Bson.Int i) else None) (numbered (items arg)) in
    match matching with
    | [] -> say [ ("schemasNotSatisfied", Array (each (fun s -> schema s v) (items arg))) ]
    | several -> say [ because "more than one subschema matched"; ("matchingSchemaIndexes", Array several) ])
  | "not" -> say [ because "child expression matched" ]
  | "items" -> (
    let at (i, item) = match schema (match arg with Array l -> Option.value ~default:empty (List.nth_opt l i) | s -> s) item with [] -> None | l -> Some (i, l) in
    match List.find_map at (numbered elements) with
    | Some (i, details) -> say [ because "At least one item did not match the sub-schema"; ("itemIndex", Int i); ("details", Array details) ]
    | None -> of_value "items did not match")
  | "minProperties" | "maxProperties" ->
    say [ ("specifiedAs", Document specified); because "specified number of properties was not satisfied"; ("numberOfProperties", Int (n (Bson.fields v))) ]
  | "properties" ->
    let one (name, s) =
      match Option.map (schema s) (Bson.get v name) with
      | None | Some [] -> None
      | Some details ->
        let told = List.filter (fun (k, _) -> k = "title" || k = "description") (Bson.fields s) in
        Some (Bson.Document ((("propertyName", Bson.str name) :: told) @ [ ("details", Bson.Array details) ]))
    in
    say [ ("propertiesNotSatisfied", Array (List.filter_map one (Bson.fields arg))) ]
  | "patternProperties" ->
    let one (pattern, s) =
      let of_field (name, value) =
        if not (matches (Bson.doc [ ("n", Regex { pattern; options = "" }) ]) (Bson.doc [ ("n", String name) ])) then None
        else match schema s value with
          | [] -> None
          | details -> Some (Bson.doc [ ("propertyName", String name); ("regexMatched", String pattern); ("details", Array details) ])
      in
      List.filter_map of_field (Bson.fields v)
    in
    say [ ("details", Array (List.concat_map one (Bson.fields arg))) ]
  | "additionalProperties" ->
    let known = List.map fst (Bson.fields (Option.value ~default:empty (Bson.get s "properties"))) in
    let other = List.filter (fun name -> not (List.mem name known)) (List.map fst (Bson.fields v)) in
    say [ ("specifiedAs", Document specified); ("additionalProperties", texts other) ]
  | "dependencies" ->
    let one (name, needed) =
      match (needed, Bson.get v name) with
      | _, None -> None
      | Bson.Array _, _ -> ( match lacking (names needed) v with [] -> None | l -> Some (Bson.doc [ ("conditionalProperty", String name); ("missingProperties", texts l) ]))
      | s, _ -> ( match schema s v with [] -> None | l -> Some (Bson.doc [ ("conditionalProperty", String name); ("details", Array l) ]))
    in
    say [ ("failingDependencies", Array (List.filter_map one (Bson.fields arg))) ]
  | "required" -> say [ ("specifiedAs", Document specified); ("missingProperties", texts (lacking (names arg) v)) ]
  | _ -> of_value "it did not match"

(* ---- a selector ---------------------------------------------------------------------------------------------- *)

(* one for each condition: a field can have several *)
let clauses selector =
  let of_field (name, v) =
    match v with
    | Bson.Document ((op, _) :: _ :: _ as ops) when Bson.is_operator_key op && not (Bson.is_operator_key name || List.mem_assoc "$regex" ops) ->
      List.map (fun op -> Bson.Document [ (name, Bson.Document [ op ]) ]) ops
    | _ -> [ Bson.Document [ (name, v) ] ]
  in
  List.concat_map of_field (Bson.fields selector)

let at path doc =
  let found = ref [] in
  ignore (Path.exists (Path.parse path) ~open_last:false ~missing:false (fun v -> found := v :: !found; false) doc);
  List.rev !found

(* what an operator asks about: arrays have been opened, but for those that ask about an array *)
let considered op values =
  if List.mem op [ "$size"; "$all"; "$elemMatch" ] then values
  else List.concat_map (function Bson.Array l -> l | v -> [ v ]) values

let shown = function [ v ] -> ("consideredValue", v) | several -> ("consideredValues", Bson.Array several)
let types values = List.sort_uniq String.compare (List.map Schema.type_name values)
let one_or_more name = function [] -> [] | [ v ] -> [ (name, Bson.str v) ] | several -> [ (name ^ "s", texts several) ]

(* an operator that is for some types only says so, if no value has one of them *)
let expected =
  let numbers = [ "decimal"; "double"; "int"; "long" ] in
  function
  | "$regex" -> [ "regex"; "string"; "symbol" ]
  | "$mod" -> numbers
  | "$bitsAllSet" | "$bitsAnySet" | "$bitsAllClear" | "$bitsAnyClear" -> "binData" :: numbers
  | "$size" | "$elemMatch" -> [ "array" ]
  | _ -> []

let is_place : Bson.t -> bool =
  let numbers a b = Bson.as_float a <> None && Bson.as_float b <> None in
  function
  | Document ((_, a) :: (_, b) :: _) as d -> numbers a b || Bson.get d "coordinates" <> None
  | Array (a :: b :: _) -> numbers a b
  | _ -> false

let reason op arg ~holds =
  match op with
  | "$exists" -> if Expr.truthy arg <> holds then "path does not exist" else "path does exist"
  | "$ne" -> if holds then "comparison failed" else "comparison succeeded"
  | "$in" -> if holds then "matching value found in array" else "no matching value found in array"
  | "$nin" -> if holds then "no matching value found in array" else "matching value found in array"
  | "$type" -> if holds then "type did match" else "type did not match"
  | "$regex" -> if holds then "regular expression did match" else "regular expression did not match"
  | "$mod" -> if holds then "$mod did evaluate to expected remainder" else "$mod did not evaluate to expected remainder"
  | "$size" -> if holds then "array length was equal to given size" else "array length was not equal to given size"
  | "$all" -> if holds then "array did contain all specified values" else "array did not contain all specified values"
  | "$elemMatch" -> if holds then "array did satisfy the child predicate" else "array did not satisfy the child predicate"
  | "$bitsAllSet" | "$bitsAnySet" | "$bitsAllClear" | "$bitsAnyClear" -> if holds then "bitwise operator matched successfully" else "bitwise operator failed to match"
  | "$geoWithin" ->
    if holds then "at least one of considered geometries was contained within the expression’s geometry"
    else "none of the considered geometries were contained within the expression’s geometry"
  | "$geoIntersects" ->
    if holds then "at least one of considered geometries intersected the expression’s geometry"
    else "none of the considered geometries intersected the expression’s geometry"
  | _ -> if holds then "comparison succeeded" else "comparison failed"

let say op fields = Bson.Document (("operatorName", Bson.str op) :: fields)

(* [holds] if that it matches is what is wrong, as below [$not] *)
let rec details ~holds selector doc =
  match clauses selector with
  | [ one ] -> clause ~holds one doc
  | several -> say "$and" [ (if holds then "clausesSatisfied" else "clausesNotSatisfied"), those ~holds several doc ]

and those ~holds selectors doc =
  let one (i, s) = if matches s doc = holds then Some (entry "details" (i, details ~holds s doc)) else None in
  Bson.Array (List.filter_map one (numbered selectors))

and clause ~holds selector doc =
  let specified = ("specifiedAs", selector) in
  match selector with
  | Document [ (("$and" | "$or") as op, Array l) ] -> say op [ ((if holds then "clausesSatisfied" else "clausesNotSatisfied"), those ~holds l doc) ]
  | Document [ ("$nor", Array l) ] -> say "$nor" [ ((if holds then "clausesNotSatisfied" else "clausesSatisfied"), those ~holds:(not holds) l doc) ]
  | Document [ ("$jsonSchema", _) ] when holds -> say "$jsonSchema" [ specified; because "schema matched" ]
  | Document [ ("$jsonSchema", s) ] ->
    let told = List.filter (fun (k, _) -> k = "title" || k = "description") (Bson.fields s) in
    say "$jsonSchema" (told @ [ ("schemaRulesNotSatisfied", Array (schema s doc)) ])
  | Document [ ("$expr", _) ] ->
    say "$expr" [ specified; because (if holds then "expression did match" else "expression did not match"); ("expressionResult", Bool holds) ]
  | Document [ (path, Document [ ("$not", condition) ]) ] -> say "$not" [ ("details", details ~holds:(not holds) (Document [ (path, condition) ]) doc) ]
  | Document [ (path, condition) ] -> (
    let op, arg =
      match condition with
      | Document (((op, arg) :: _) as ops) when Bson.is_operator_key op -> if List.mem_assoc "$regex" ops then ("$regex", arg) else (op, arg)
      | Regex _ -> ("$regex", condition)
      | v -> ("$eq", v)
    in
    match at path doc with
    | _ when op = "$exists" -> say op [ specified; because (reason op arg ~holds) ]
    | [] -> say op [ specified; because "field was missing" ]
    | found ->
      let values = considered op found and expected = expected op in
      let types = types values in
      if expected <> [] && not (List.exists (fun t -> List.mem t expected) types) then
        say op ([ specified; because "type did not match" ] @ one_or_more "consideredType" types @ one_or_more "expectedType" expected @ [ shown values ])
      else
        let nowhere = List.mem op [ "$geoWithin"; "$geoIntersects" ] && not (List.exists is_place (found @ values)) in
        let why = if nowhere then "could not find a valid geometry at the given path" else reason op arg ~holds in
        say op ([ specified; because why; shown values ] @ if op = "$type" then one_or_more "consideredType" types else []))
  | _ -> empty

let info ~rule doc =
  Bson.doc [ ("failingDocumentId", Option.value ~default:Bson.Null (Bson.get doc "_id")); ("details", details ~holds:false rule doc) ]
