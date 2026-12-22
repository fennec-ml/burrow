open Refused

let types =
  [ ("double", 1); ("string", 2); ("object", 3); ("array", 4); ("binData", 5); ("undefined", 6); ("objectId", 7); ("bool", 8);
    ("date", 9); ("null", 10); ("regex", 11); ("dbPointer", 12); ("javascript", 13); ("symbol", 14);
    ("javascriptWithScope", 15); ("int", 16); ("timestamp", 17); ("long", 18); ("decimal", 19); ("minKey", -1);
    ("maxKey", 127) ]

let type_code : Bson.t -> int = function
  | Float _ -> 1
  | String _ -> 2
  | Document _ -> 3
  | Array _ -> 4
  | Binary _ -> 5
  | Object_id _ -> 7
  | Bool _ -> 8
  | Date _ -> 9
  | Null -> 10
  | Regex _ -> 11
  | Code _ -> 13
  | Symbol _ -> 14
  | Code_with_scope _ -> 15
  | Int n -> if Bson.is_int32 n then 16 else 18
  | Timestamp _ -> 17
  | Int64 _ -> 18
  | Decimal128 _ -> 19
  | Min_key -> -1
  | Max_key -> 127

let type_name v =
  let code = type_code v in
  fst (List.find (fun (_, c) -> c = code) types)

let numbers = [ 1; 16; 18; 19 ]

let rec type_codes : Bson.t -> int list = function
  | String "number" -> numbers
  | String s -> ( match List.assoc_opt s types with Some c -> [ c ] | None -> refuse 2 "Unknown type name alias: %s" s)
  | Array (_ :: _ as l) -> List.concat_map type_codes l
  | v -> (
    match Bson.as_float v with
    | Some f when List.exists (fun (_, c) -> float_of_int c = f) types -> [ int_of_float f ]
    | _ -> refuse 2 "Invalid numerical type code: %s" (Bson.to_string v))

let length s =
  let n = ref 0 in
  String.iter (fun c -> if Char.code c land 0xc0 <> 0x80 then incr n) s;
  !n

let unique l =
  let rec go = function a :: (b :: _ as rest) -> (not (Bson.equal a b)) && go rest | _ -> true in
  go (List.sort Bson.compare l)

let rec compile (schema : Bson.t) : Bson.t -> bool =
  match schema with
  | Document keywords ->
    let tests = List.filter_map (keyword keywords) keywords in
    fun v -> List.for_all (fun test -> test v) tests
  | _ -> refuse 14 "$jsonSchema must be an object"

and keyword all (name, (arg : Bson.t)) : (Bson.t -> bool) option =
  let wrong what = refuse 14 "$jsonSchema keyword '%s' must be %s" name what in
  let count () =
    match Bson.as_float arg with
    | Some f when f >= 0. && Float.is_integer f -> int_of_float f
    | _ -> wrong "a non-negative integer"
  in
  let schemas () = match arg with Array (_ :: _ as l) -> List.map compile l | _ -> wrong "a non-empty array" in
  let strings (v : Bson.t) =
    match v with Array l -> List.map (function Bson.String s -> s | _ -> wrong "strings") l | _ -> wrong "an array"
  in
  let on_string f = Some (function Bson.String s -> f s | _ -> true) in
  let on_array f = Some (function Bson.Array l -> f l | _ -> true) in
  let on_object f = Some (function Bson.Document d -> f d | _ -> true) in
  let named = function Bson.Document d -> d | _ -> wrong "an object" in
  let bound exclusive holds =
    if Bson.type_rank arg <> 2 then wrong "a number";
    let strict = List.assoc_opt exclusive all = Some (Bson.Bool true) in
    Some
      (fun v ->
        Bson.type_rank v <> 2
        || match Bson.compare v arg with 0 -> not strict | c -> holds c)
  in
  match name with
  | "bsonType" ->
    let codes = type_codes arg in
    Some (fun v -> List.mem (type_code v) codes)
  | "type" ->
    let codes =
      (match arg with String s -> [ s ] | v -> strings v)
      |> List.concat_map (function
           | "number" -> numbers
           | "boolean" -> [ 8 ]
           | ("string" | "object" | "array" | "null") as s -> [ List.assoc s types ]
           | s -> refuse 9 "Unknown type name alias: %s" s)
    in
    Some (fun v -> List.mem (type_code v) codes)
  | "enum" -> ( match arg with Array l -> Some (fun v -> List.exists (Bson.equal v) l) | _ -> wrong "an array")
  | "minimum" -> bound "exclusiveMinimum" (fun c -> c > 0)
  | "maximum" -> bound "exclusiveMaximum" (fun c -> c < 0)
  | "exclusiveMinimum" | "exclusiveMaximum" -> ( match arg with Bool _ -> None | _ -> wrong "a boolean")
  | "multipleOf" -> (
    match Bson.as_float arg with
    | Some m when m > 0. -> Some (fun v -> match Bson.as_float v with Some x -> Float.rem x m = 0. | None -> true)
    | _ -> wrong "a positive number")
  | "minLength" -> let n = count () in on_string (fun s -> length s >= n)
  | "maxLength" -> let n = count () in on_string (fun s -> length s <= n)
  | "pattern" -> (
    match arg with String s -> let p = Pattern.compile s in on_string (Pattern.matches p) | _ -> wrong "a string")
  | "minItems" -> let n = count () in on_array (fun l -> List.compare_length_with l n >= 0)
  | "maxItems" -> let n = count () in on_array (fun l -> List.compare_length_with l n <= 0)
  | "minProperties" -> let n = count () in on_object (fun l -> List.compare_length_with l n >= 0)
  | "maxProperties" -> let n = count () in on_object (fun l -> List.compare_length_with l n <= 0)
  | "uniqueItems" -> ( match arg with Bool true -> on_array unique | Bool false -> None | _ -> wrong "a boolean")
  | "items" -> (
    match arg with
    | Array l ->
      let tests = List.map compile l in
      let rec go tests l = match (tests, l) with t :: tests, v :: l -> t v && go tests l | _ -> true in
      on_array (go tests)
    | _ -> let test = compile arg in on_array (List.for_all test))
  | "additionalItems" -> (
    match List.assoc_opt "items" all with
    | Some (Array l) ->
      let test = match arg with Bool b -> fun _ -> b | _ -> compile arg in
      let known = List.length l in
      on_array (fun l -> List.for_all test (List.filteri (fun i _ -> i >= known) l))
    | _ -> None)
  | "properties" ->
    let tests = List.map (fun (k, s) -> (k, compile s)) (named arg) in
    on_object (fun d -> List.for_all (fun (k, test) -> match Bson.field k d with Some v -> test v | None -> true) tests)
  | "patternProperties" ->
    let tests = List.map (fun (k, s) -> (Pattern.compile k, compile s)) (named arg) in
    on_object (List.for_all (fun (k, v) -> List.for_all (fun (p, test) -> (not (Pattern.matches p k)) || test v) tests))
  | "additionalProperties" ->
    let test = match arg with Bool b -> fun _ -> b | _ -> compile arg in
    let of_ key = match List.assoc_opt key all with Some (Bson.Document d) -> List.map fst d | _ -> [] in
    let known = of_ "properties" and patterns = List.map Pattern.compile (of_ "patternProperties") in
    on_object
      (List.for_all (fun (k, v) -> List.mem k known || List.exists (fun p -> Pattern.matches p k) patterns || test v))
  | "required" ->
    let names = strings arg in
    if names = [] then wrong "a non-empty array";
    on_object (fun d -> List.for_all (fun k -> Bson.field k d <> None) names)
  | "dependencies" ->
    let tests =
      List.map
        (fun (k, (v : Bson.t)) ->
          match v with
          | Array _ -> let names = strings v in (k, fun d -> List.for_all (fun k -> Bson.field k d <> None) names)
          | _ -> let test = compile v in (k, fun d -> test (Bson.Document d)))
        (named arg)
    in
    on_object (fun d -> List.for_all (fun (k, test) -> Bson.field k d = None || test d) tests)
  | "allOf" -> let l = schemas () in Some (fun v -> List.for_all (fun test -> test v) l)
  | "anyOf" -> let l = schemas () in Some (fun v -> List.exists (fun test -> test v) l)
  | "oneOf" -> let l = schemas () in Some (fun v -> List.compare_length_with (List.filter (fun test -> test v) l) 1 = 0)
  | "not" -> let test = compile arg in Some (fun v -> not (test v))
  | "title" | "description" -> ( match arg with String _ -> None | _ -> wrong "a string")
  | _ -> refuse 9 "Unknown $jsonSchema keyword: %s" name
