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

let type_codes (v : Bson.t) =
  let one : Bson.t -> int list = function
    | String "number" -> numbers
    | String s -> ( match List.assoc_opt s types with Some c -> [ c ] | None -> refuse 2 "Unknown type name alias: %s" s)
    | v -> (
      match Bson.as_float v with
      | Some f when List.exists (fun (_, c) -> float_of_int c = f) types -> [ int_of_float f ]
      | Some _ -> refuse 2 "Invalid numerical type code: %s" (Bson.to_string v)
      | None -> refuse 14 "type must be represented as a number or a string")
  in
  match v with
  | Array [] -> refuse 9 "$type must match at least one type"
  | Array l -> List.concat_map one l
  | v -> one v

let natural ?(code = 9) name v =
  match Num.to_int64 v with
  | Some n when n >= 0L -> n
  | _ -> refuse code "Expected a non-negative whole number in: %s: %s" name (Bson.to_string v)

(* a null byte has a number of its own in expressions *)
let pattern ?options p = try Pattern.compile ?options p with Refused (51109, why) -> refuse 2 "%s" why

(* ---- the tests ------------------------------------------------------------------ *)

(* in characters *)
let length s =
  let rec go n i = if i = String.length s then n else go (if Char.code (String.unsafe_get s i) land 0xc0 = 0x80 then n else n + 1) (i + 1) in
  go 0 0

(* here the order of fields does not count *)
let rec ordered : Bson.t -> Bson.t = function
  | Document d -> Document (List.sort (fun (a, _) (b, _) -> String.compare a b) (List.map (fun (k, v) -> (k, ordered v)) d))
  | Array l -> Array (List.map ordered l)
  | v -> v

let unique l =
  let rec apart = function a :: (b :: _ as rest) -> (not (Bson.equal a b)) && apart rest | _ -> true in
  apart (List.sort Bson.compare (List.map ordered l))

let multiple_of (by : Bson.t) (v : Bson.t) =
  match (v, by) with
  | (Int _ | Int64 _), (Int _ | Int64 _) -> Int64.rem (Option.get (Num.to_int64 v)) (Option.get (Num.to_int64 by)) = 0L
  | _ ->
    let decimal = function Bson.Float f -> Decimal.of_float f | v -> Bson.decimal v in
    Decimal.(compare (rem (decimal v) (decimal by)) zero) = 0

(* in the order in which MongoDB reads them, so that of two mistakes the same one is told *)
let keywords =
  [ "description"; "title"; "type"; "bsonType"; "pattern"; "maxLength"; "minLength"; "multipleOf"; "maximum"; "exclusiveMaximum"; "minimum"; "exclusiveMinimum";
    "minItems"; "maxItems"; "uniqueItems"; "items"; "additionalItems"; "encrypt"; "encryptMetadata"; "required"; "properties"; "patternProperties";
    "additionalProperties"; "minProperties"; "maxProperties"; "dependencies"; "allOf"; "anyOf"; "oneOf"; "not"; "enum" ]

let is_object : Bson.t -> bool = function Document _ -> true | _ -> false
let is_array : Bson.t -> bool = function Array _ -> true | _ -> false
let is_string : Bson.t -> bool = function String _ -> true | _ -> false

(* Such a test is written out, [fun v -> f x v] and not [f x], and makes no functions when it runs: in JavaScript both are slow. *)
type test = Bson.t -> bool

let anything (_ : Bson.t) = true

let rec every tests v = match tests with [] -> true | test :: rest -> test v && every rest v
let all = function [] -> anything | [ test ] -> test | tests -> fun v -> every tests v

(* A name with dots is a path, as in a selector, and may lead to several values. Then each keyword asks on its own whether one of
   them passes: [at] turns a test of a value into one of what the path starts from. *)
let rec compile ?(at = fun ~open_last:_ test -> test) (schema : Bson.t) : test =
  match schema with
  | Document given ->
    let rec check = function
      | [] -> ()
      | (name, _) :: rest ->
        if not (List.mem name keywords) then refuse 9 "Unknown $jsonSchema keyword: %s" name;
        if List.mem_assoc name rest then refuse 9 "Duplicate $jsonSchema keyword: %s" name;
        check rest
    in
    check given;
    let tests = List.filter_map (fun name -> Option.bind (List.assoc_opt name given) (keyword ~at given name)) keywords in
    all tests
  | _ -> refuse 14 "$jsonSchema must be an object"

(* [None] if it asks for nothing *)
and keyword ~(at : open_last:bool -> test -> test) given name (arg : Bson.t) : test option =
  let wrong what = refuse 14 "$jsonSchema keyword '%s' must be %s" name what in
  let invalid why = refuse 9 "$jsonSchema keyword '%s' %s" name why in
  (* most keywords ask nothing of a value of another type *)
  let only is ~open_last test = let its = at ~open_last:false is and test = at ~open_last test in Some (fun v -> test v || not (its v)) in
  let on_number test = only Num.is_number ~open_last:true (fun v -> Num.is_number v && test v) in
  let on_string test = only is_string ~open_last:true (function String s -> test s | _ -> false) in
  let on_array test = only is_array ~open_last:false (function Array l -> test l | _ -> false) in
  let on_object test = only is_object ~open_last:false (fun v -> is_object v && test v) in
  let on_fields test = on_object (fun v -> test (Bson.fields v)) in
  let count () = Int64.to_int (min (natural name arg) 0x3fffffffL) in
  let number () = if not (Num.is_number arg) then wrong "a number" in
  let named () = match arg with Document d -> d | _ -> wrong "an object" in
  let schemas ?at () =
    match arg with
    | Array [] -> refuse 2 "$jsonSchema keyword '%s' must be a non-empty array" name
    | Array l -> List.map (fun s -> compile ?at s) l
    | _ -> wrong "an array"
  in
  let schema_or_bool () = match arg with Bool b -> fun _ -> b | Document _ -> compile arg | _ -> wrong "an object or a boolean" in
  let strings ?(none = "cannot be an empty array") (v : Bson.t) =
    let add seen (v : Bson.t) =
      match v with
      | String s -> if List.mem s seen then invalid ("has a duplicate: " ^ s) else s :: seen
      | _ -> wrong "an array of strings"
    in
    match v with Array [] -> invalid none | Array l -> List.fold_left add [] l | _ -> wrong "an array of strings"
  in
  let names (v : Bson.t) =
    match v with String s -> [ s ] | Array _ -> strings ~none:"must name at least one type" v | _ -> wrong "either a string or an array of strings"
  in
  let aliases v = List.concat_map (fun s -> type_codes (String s)) (names v) in
  let one_of codes = Some (at ~open_last:false (fun v -> List.memq (type_code v) codes)) in
  let has name = let path = Path.parse name in fun v -> Path.exists path ~open_last:false ~missing:false anything v in
  let all_there names = all (List.map has names) in
  let property (name, schema) =
    let path = Path.parse name in
    if path.rest = None then let test = compile schema in fun v -> Path.exists path ~open_last:false ~missing:true test v
    else
      let at ~open_last test v = Path.exists path ~open_last ~missing:false test v in
      let there = has name and test = compile ~at schema in
      fun v -> test v || not (there v)
  in
  let bound exclusive holds =
    number ();
    let strict =
      match List.assoc_opt exclusive given with None -> false | Some (Bson.Bool b) -> b | Some _ -> refuse 14 "$jsonSchema keyword '%s' must be a boolean" exclusive
    in
    let to_nan = Num.is_nan arg in
    on_number (fun v -> match Bson.compare v arg with 0 -> not strict | c -> holds c && not (to_nan || Num.is_nan v))
  in
  let beside other = if List.mem_assoc other given then None else invalid ("needs " ^ other) in
  match name with
  | "title" | "description" -> if is_string arg then None else wrong "a string"
  | "type" ->
    if List.mem_assoc "bsonType" given then invalid "cannot stand beside 'bsonType'";
    let code = function
      | "number" -> numbers
      | "boolean" -> [ 8 ]
      | ("string" | "object" | "array" | "null") as s -> [ List.assoc s types ]
      | "integer" -> refuse 9 "$jsonSchema type 'integer' is not currently supported"
      | s -> refuse 2 "Unknown type name alias: %s" s
    in
    one_of (List.concat_map code (names arg))
  | "bsonType" -> one_of (aliases arg)
  | "pattern" -> ( match arg with String s -> let p = pattern s in on_string (fun s -> Pattern.matches p s) | _ -> wrong "a string")
  | "maxLength" -> let n = count () in on_string (fun s -> length s <= n)
  | "minLength" -> let n = count () in on_string (fun s -> length s >= n)
  | "multipleOf" ->
    number ();
    if Num.is_nan arg || Bson.equal arg (Float infinity) then refuse 2 "divisor cannot be NaN or infinite";
    if Bson.compare arg (Int 0) <= 0 then invalid "must have a positive value";
    on_number (fun v -> multiple_of arg v)
  | "maximum" -> bound "exclusiveMaximum" (fun c -> c < 0)
  | "minimum" -> bound "exclusiveMinimum" (fun c -> c > 0)
  | "exclusiveMaximum" -> beside "maximum"
  | "exclusiveMinimum" -> beside "minimum"
  | "minItems" -> let n = count () in on_array (fun l -> List.compare_length_with l n >= 0)
  | "maxItems" -> let n = count () in on_array (fun l -> List.compare_length_with l n <= 0)
  | "uniqueItems" -> ( match arg with Bool true -> on_array unique | Bool false -> None | _ -> wrong "a boolean")
  | "items" -> (
    match arg with
    | Array l ->
      let tests = List.map compile l in
      let rec go tests l = match (tests, l) with t :: tests, v :: l -> t v && go tests l | _ -> true in
      on_array (fun l -> go tests l)
    | Document _ -> let test = compile arg in on_array (fun l -> List.for_all test l)
    | _ -> wrong "an array or an object")
  | "additionalItems" -> (
    let test = schema_or_bool () in
    match List.assoc_opt "items" given with
    | Some (Array known) -> on_array (fun l -> List.for_all test (List.filteri (fun i _ -> i >= List.length known) l))
    | _ -> None)
  | "encrypt" ->
    if List.mem_assoc "type" given || List.mem_assoc "bsonType" given then invalid "implies a type and cannot stand beside another";
    let fits =
      match List.assoc_opt "bsonType" (named ()) with
      | None -> fun _ -> true
      (* the first byte tells how it was encrypted, 16 name the key, and then comes the type that it had *)
      | Some v -> let codes = aliases v in fun s -> String.length s > 17 && (s.[0] = '\001' || s.[0] = '\002') && List.mem (Char.code s.[17]) codes
    in
    Some (at ~open_last:false (function Binary { subtype = 6; data } -> fits data | _ -> false))
  | "encryptMetadata" -> if named () = [] then invalid "cannot be an empty object" else None
  | "required" -> on_object (all_there (strings arg))
  | "properties" -> on_object (all (List.map property (named ())))
  | "patternProperties" ->
    let tests = List.map (fun (k, s) -> (name_pattern k, compile s)) (named ()) in
    on_fields (fun d -> List.for_all (fun (k, v) -> List.for_all (fun (p, test) -> (not (Pattern.matches p k)) || test v) tests) d)
  | "additionalProperties" ->
    let test = schema_or_bool () in
    let of_ key = match List.assoc_opt key given with Some (Bson.Document d) -> List.map fst d | _ -> [] in
    let known = of_ "properties" and patterns = List.map name_pattern (of_ "patternProperties") in
    let allowed (k, v) = List.exists (fun name -> String.equal name k) known || List.exists (fun p -> Pattern.matches p k) patterns || test v in
    on_fields (fun d -> List.for_all allowed d)
  | "minProperties" -> let n = count () in on_fields (fun l -> List.compare_length_with l n >= 0)
  | "maxProperties" -> let n = count () in on_fields (fun l -> List.compare_length_with l n <= 0)
  | "dependencies" ->
    let then_ (v : Bson.t) =
      match v with Array _ -> all_there (strings v) | Document _ -> compile v | _ -> wrong "made of objects and arrays"
    in
    let one (k, v) = let there = has k and test = then_ v in fun v -> (not (there v)) || test v in
    on_object (all (List.map one (named ())))
  | "allOf" -> Some (all (schemas ~at ()))
  | "anyOf" -> let l = schemas ~at () in Some (fun v -> List.exists (fun test -> test v) l)
  | "oneOf" -> let l = schemas ~at () in Some (fun v -> List.compare_length_with (List.filter (fun test -> test v) l) 1 = 0)
  | "not" -> let test = compile ~at arg in Some (fun v -> not (test v))
  | _ (* enum *) -> (
    match arg with
    | Array [] -> invalid "cannot be an empty array"
    | Array l ->
      if not (unique l) then invalid "cannot contain duplicate values";
      let l = List.map ordered l in
      Some (at ~open_last:false (fun v -> let v = ordered v in List.exists (Bson.equal v) l))
    | _ -> wrong "an array")

(* MongoDB has another number for these *)
and name_pattern k = try Pattern.compile k with Refused (_, why) -> refuse 2 "%s" why

let compile schema = compile schema
