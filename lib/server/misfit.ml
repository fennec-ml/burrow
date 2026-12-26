open Query

let empty = Bson.Document []
let matches ?vars selector doc = Matcher.matches (Matcher.compile ?vars selector) doc
let because why = ("reason", Bson.str why)
let never_met = because "expression always evaluates to false"
let error code why = Bson.doc [ ("code", Int code); ("codeName", String (Codes.name code)); ("errmsg", String why) ]
let numbered l = List.mapi (fun i x -> (i, x)) l
let entry name ?(told = []) (index, details) = Bson.Document ((("index", Bson.Int index) :: told) @ [ (name, details) ])

(* ---- a schema ------------------------------------------------------------------------------------------- *)

(* whether a value alone meets some of the rules *)
let meets rules v = matches (Bson.doc [ ("$jsonSchema", Bson.doc [ ("properties", Bson.doc [ ("v", Bson.Document rules) ]) ]) ]) (Bson.doc [ ("v", v) ])

(* What is told comes in this order, however it is written. Rules for a type are none where another type is wanted. *)
let for_types =
  [ ([ "number"; "int"; "long"; "double"; "decimal" ], [ "multipleOf"; "maximum"; "minimum" ]); ([ "string" ], [ "pattern"; "maxLength"; "minLength" ]);
    ([ "array" ], [ "minItems"; "maxItems"; "uniqueItems"; "items"; "additionalItems" ]);
    ([ "object" ], [ "properties"; "additionalProperties"; "patternProperties"; "required"; "minProperties"; "maxProperties" ]) ]

let for_all = [ "encrypt"; "dependencies"; "allOf"; "anyOf"; "oneOf"; "not"; "enum"; "bsonType"; "type" ]

let order s =
  let wanted = List.find_map (fun name -> match Bson.get s name with Some (Bson.String t) -> Some t | _ -> None) [ "bsonType"; "type" ] in
  let of_types (types, rules) = match wanted with Some t when not (List.mem t types) -> [] | _ -> rules in
  List.concat_map of_types for_types @ for_all

let told s = List.filter_map (fun name -> Option.map (fun v -> (name, v)) (Bson.get s name)) [ "title"; "description" ]
let texts l = Bson.Array (List.map Bson.str l)
let names = function Bson.Array l -> List.filter_map (function Bson.String s -> Some s | _ -> None) l | _ -> []
let items = function Bson.Array l -> l | _ -> []
let lacking wanted v = List.filter (fun name -> Bson.get v name = None) wanted
let is_named pattern name = matches (Bson.doc [ ("n", Regex { pattern; options = "" }) ]) (Bson.doc [ ("n", String name) ])

let rec duplicate seen = function [] -> Bson.Null | v :: rest -> if List.exists (Bson.equal v) seen then v else duplicate (v :: seen) rest

(* what the rules beside [additionalItems] and [additionalProperties] say nothing about *)
let more_items s v =
  match Bson.get s "items" with Some (Array known) -> List.filter (fun (i, _) -> i >= List.length known) (numbered (items v)) | _ -> []

let more_fields s v =
  let beside name = List.map fst (Bson.fields (Option.value ~default:empty (Bson.get s name))) in
  let known = beside "properties" and patterns = beside "patternProperties" in
  List.filter (fun (name, _) -> not (List.mem name known || List.exists (fun pattern -> is_named pattern name) patterns)) (Bson.fields v)

let rec schema s v = List.filter_map (fun name -> Option.bind (Bson.get s name) (fun arg -> rule s name arg v)) (order s)

and rule s name (arg : Bson.t) v =
  let say fields = Some (Bson.Document (("operatorName", Bson.str name) :: fields)) in
  (* the first place that does not match the schema for all of them *)
  let first why where places =
    let one (place, v) = match schema arg v with [] -> None | l -> Some [ because why; (where place); ("details", Bson.Array l) ] in
    Option.bind (List.find_map one places) (fun fields -> say (told arg @ fields))
  in
  let index i = ("itemIndex", Bson.Int i) and property name = ("failingProperty", Bson.str name) in
  match (name, arg) with
  | "additionalItems", Document _ -> first "At least one additional item did not match the sub-schema" index (more_items s v)
  | "additionalProperties", Document _ -> first "at least one additional property did not match the subschema" property (more_fields s v)
  | "items", Document _ -> first "At least one item did not match the sub-schema" index (numbered (items v))
  | ("additionalItems" | "additionalProperties"), Bool true -> None
  | "additionalItems", _ -> (
    match more_items s v with
    | [] -> None
    | more -> say [ ("specifiedAs", Document [ (name, arg) ]); because "found additional items"; (name, Array (List.map snd more)) ])
  | "additionalProperties", _ -> (
    match more_fields s v with [] -> None | more -> say [ ("specifiedAs", Document [ (name, arg) ]); (name, texts (List.map fst more)) ])
  | _ ->
    let strict = match name with "minimum" -> [ "exclusiveMinimum" ] | "maximum" -> [ "exclusiveMaximum" ] | _ -> [] in
    let rules = (name, arg) :: List.filter (fun (name, _) -> List.mem name strict) (Bson.fields s) in
    if meets rules v then None else say (broken name arg v ~rules)

and broken name arg v ~rules =
  let elements = items v and n = List.length in
  let specified = ("specifiedAs", Bson.Document rules) in
  let of_value ?(more = []) why = [ specified; because why; ("consideredValue", v) ] @ more in
  let length = ("numberOfItems", Bson.Int (n elements)) in
  let unsatisfied () =
    let one (i, s) = match schema s v with [] -> None | l -> Some (entry "details" ~told:(told s) (i, Bson.Array l)) in
    [ ("schemasNotSatisfied", Bson.Array (List.filter_map one (numbered (items arg)))) ]
  in
  match name with
  | "bsonType" | "type" -> of_value "type did not match" ~more:[ ("consideredType", Bson.str (Schema.type_name v)) ]
  | "enum" -> of_value "value was not found in enum"
  | "multipleOf" -> of_value "considered value is not a multiple of the specified value"
  | "minimum" | "maximum" -> of_value "comparison failed"
  | "pattern" -> of_value "regular expression did not match"
  | "minLength" | "maxLength" -> of_value "specified string length was not satisfied"
  | "minItems" | "maxItems" -> of_value "array did not match specified length" ~more:[ length ]
  | "uniqueItems" -> of_value "found a duplicate item" ~more:[ ("duplicatedValue", duplicate [] elements) ]
  | "allOf" | "anyOf" -> unsatisfied ()
  | "oneOf" -> (
    match List.filter_map (fun (i, s) -> if schema s v = [] then Some (Bson.Int i) else None) (numbered (items arg)) with
    | [] -> unsatisfied ()
    | several -> [ because "more than one subschema matched"; ("matchingSchemaIndexes", Array several) ])
  | "not" -> [ because "child expression matched" ]
  | "encrypt" -> [ because "value was not encrypted" ]
  | "items" ->
    let one (i, s) =
      match Option.map (schema s) (List.nth_opt elements i) with
      | None | Some [] -> None
      | Some l -> Some (Bson.doc [ ("itemIndex", Int64 (Int64.of_int i)); ("details", Array l) ])
    in
    [ ("details", Array (List.filter_map one (numbered (items arg)))) ]
  | "minProperties" | "maxProperties" ->
    [ specified; because "specified number of properties was not satisfied"; ("numberOfProperties", Int (n (Bson.fields v))) ]
  | "properties" ->
    let one (name, s) =
      match Option.map (schema s) (Bson.get v name) with
      | None | Some [] -> None
      | Some l -> Some (Bson.Document ((("propertyName", Bson.str name) :: told s) @ [ ("details", Bson.Array l) ]))
    in
    [ ("propertiesNotSatisfied", Array (List.filter_map one (Bson.fields arg))) ]
  | "patternProperties" ->
    let one (pattern, s) =
      let of_field (name, v) =
        match if is_named pattern name then schema s v else [] with
        | [] -> None
        | l -> Some (Bson.Document ((("propertyName", Bson.str name) :: told s) @ [ ("regexMatched", Bson.str pattern); ("details", Array l) ]))
      in
      List.find_map of_field (Bson.fields v)
    in
    [ ("details", Array (List.filter_map one (Bson.fields arg))) ]
  | "dependencies" ->
    let about name what = function [] -> None | l -> Some (Bson.doc [ ("conditionalProperty", String name); (what, Array l) ]) in
    let one (name, needed) =
      match (needed, Bson.get v name) with
      | _, None -> None
      | Bson.Array _, _ -> about name "missingProperties" (List.map Bson.str (lacking (names needed) v))
      | s, _ -> about name "details" (schema s v)
    in
    [ ("failingDependencies", Array (List.filter_map one (Bson.fields arg))) ]
  | "required" -> [ specified; ("missingProperties", texts (lacking (names arg) v)) ]
  | _ -> of_value "it did not match"

(* ---- a selector ---------------------------------------------------------------------------------------------- *)

(* one for each condition: a field can have several *)
let clauses selector =
  let of_field (name, v) =
    match v with
    | _ when name = "$comment" -> []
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

let expression ~vars ~holds specified e doc =
  let why =
    match Expr.run (Expr.compile ~vars e) doc with
    | exception Refused.Refused (code, why) -> [ because "failed to evaluate aggregation expression"; ("details", error code why) ]
    | v ->
      because (if holds then "expression did match" else "expression did not match") :: (if v == Expr.missing then [] else [ ("expressionResult", v) ])
  in
  say "$expr" (specified :: why)

(* No document can be an array. *)
let is_never_met s =
  let wanted name = match Bson.get s name with None -> true | Some (String t) -> t = "object" | Some types -> List.mem "object" (names types) in
  not (wanted "bsonType" && wanted "type")

(* [holds] if that it matches is what is wrong, as below [$not] *)
let rec details ~vars ~holds selector doc =
  match clauses selector with
  | [ one ] -> clause ~vars ~holds one doc
  | several -> say "$and" [ (if holds then "clausesSatisfied" else "clausesNotSatisfied"), those ~vars ~holds several doc ]

and those ~vars ~holds selectors doc =
  let is_wrong s = match matches ~vars s doc with met -> met = holds | exception Refused.Refused _ -> true in
  let title : Bson.t -> _ = function Document [ ("$jsonSchema", s) ] -> told s | _ -> [] in
  let one (i, s) = if is_wrong s then Some (entry "details" ~told:(title s) (i, details ~vars ~holds s doc)) else None in
  Bson.Array (List.filter_map one (numbered selectors))

and clause ~vars ~holds selector doc =
  let specified = ("specifiedAs", selector) in
  match selector with
  | Document [ (("$and" | "$or") as op, Array l) ] -> say op [ ((if holds then "clausesSatisfied" else "clausesNotSatisfied"), those ~vars ~holds l doc) ]
  | Document [ ("$nor", Array l) ] -> say "$nor" [ ((if holds then "clausesNotSatisfied" else "clausesSatisfied"), those ~vars ~holds:(not holds) l doc) ]
  | Document [ ("$jsonSchema", _) ] when holds -> say "$jsonSchema" [ because "schema matched" ]
  | Document [ ("$jsonSchema", s) ] when is_never_met s -> say "$jsonSchema" [ specified; never_met ]
  | Document [ ("$jsonSchema", s) ] -> say "$jsonSchema" (told s @ [ ("schemaRulesNotSatisfied", Array (schema s doc)) ])
  | Document [ ("$expr", e) ] -> expression ~vars ~holds specified e doc
  | Document [ (_, Document [ (("$all" as op), Array []) ]) ] -> say op [ specified; never_met ]
  | Document [ (path, Document [ ("$not", condition) ]) ] -> say "$not" [ ("details", details ~vars ~holds:(not holds) (Document [ (path, condition) ]) doc) ]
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

(* what MongoDB finds no words for *)
let rec constant selector =
  let of_clause : Bson.t -> _ = function
    | Document [ (("$alwaysTrue" | "$alwaysFalse"), _) ] as clause -> Some clause
    | Document [ (("$and" | "$or" | "$nor"), Array l) ] -> List.find_map constant l
    | _ -> None
  in
  List.find_map of_clause (clauses selector)

let info ?collation ~rule doc =
  let why =
    match constant rule with
    | None -> [ ("details", details ~vars:{ Vars.none with collation } ~holds:false rule doc) ]
    | Some clause ->
      [ ("note", Bson.str "failed to generate document validation error");
        ("details", error 4994600 ("Cannot generate validation error details: no annotation found for expression " ^ Message.value clause)) ]
  in
  Bson.Document (("failingDocumentId", Option.value ~default:Bson.Null (Bson.get doc "_id")) :: why)

let%fixture no () = Bson.bool false

let%fixture get path answer =
  let step v name = match (v, int_of_string_opt name) with Bson.Array l, Some n -> List.nth_opt l n | v, _ -> Bson.get v name in
  Option.value ~default:Bson.Null (List.fold_left (fun v name -> Option.bind v (fun v -> step v name)) (Some answer) (String.split_on_char '.' path))

let%test_unit "why a document does not fit its schema" =
  let told schema doc = info ~rule:(Bson.doc [ ("$jsonSchema", Bson.doc schema) ]) (Bson.doc doc) |> get "details.schemaRulesNotSatisfied" in
  let same what expected got = Hunt_unit.check_eq what ~show:Bson.to_string ~expected ~got and text = Bson.doc [ ("bsonType", Bson.str "string") ] in
  let number v = Bson.array [ Bson.doc [ ("operatorName", Bson.str "bsonType"); ("specifiedAs", text); ("reason", Bson.str "type did not match"); ("consideredValue", Bson.int v); ("consideredType", Bson.str "int") ] ] in
  let others = [ ("properties", Bson.doc [ ("n", Bson.doc []) ]); ("patternProperties", Bson.doc [ ("^x", Bson.doc []) ]) ] in
  same "the first of the others"
    (Bson.array [ Bson.doc [ ("operatorName", Bson.str "additionalProperties"); ("title", Bson.str "a name"); ("reason", Bson.str "at least one additional property did not match the subschema");
             ("failingProperty", Bson.str "b"); ("details", number 2) ] ])
    (told (others @ [ ("additionalProperties", Bson.doc [ ("title", Bson.str "a name"); ("bsonType", Bson.str "string") ]) ])
       [ ("n", Bson.int 1); ("x1", Bson.int 1); ("a", Bson.str "a"); ("b", Bson.int 2); ("c", Bson.int 3) ]);
  same "all of the others"
    (Bson.array [ Bson.doc [ ("operatorName", Bson.str "additionalProperties"); ("specifiedAs", Bson.doc [ ("additionalProperties", no ()) ]); ("additionalProperties", Bson.array [ Bson.str "a"; Bson.str "b" ]) ] ])
    (told (others @ [ ("additionalProperties", no ()) ]) [ ("n", Bson.int 1); ("x1", Bson.int 1); ("a", Bson.str "a"); ("b", Bson.int 2) ]);
  let field rules = [ ("properties", Bson.doc [ ("a", Bson.doc rules) ]) ] in
  same "each with a schema of its own" (Bson.array [ Bson.doc [ ("operatorName", Bson.str "items"); ("details", Bson.array [ Bson.doc [ ("itemIndex", Int64 1L); ("details", number 5) ] ]) ] ])
    (get "0.propertiesNotSatisfied.0.details" (told (field [ ("items", Bson.array [ text; text; text ]) ]) [ ("a", Bson.array [ Bson.str "x"; Bson.int 5 ]) ]));
  let rules = function Bson.Array l -> List.map (get "operatorName") l | _ -> [] in
  let broken kind =
    let several = field [ ("bsonType", Bson.str kind); ("enum", Bson.array [ Bson.int 1 ]); ("minimum", Bson.int 9); ("multipleOf", Bson.int 2) ] in
    rules (get "0.propertiesNotSatisfied.0.details" (told several [ ("a", Bson.int 5) ]))
  in
  same "in this order" (Bson.array [ Bson.str "multipleOf"; Bson.str "minimum"; Bson.str "enum" ]) (Bson.array (broken "int"));
  same "a text has no minimum" (Bson.array [ Bson.str "enum"; Bson.str "bsonType" ]) (Bson.array (broken "string"))
