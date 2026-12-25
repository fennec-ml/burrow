open Refused
open Schema

(* in characters *)
let length s =
  let rec go n i = if i = String.length s then n else go (if Char.code (String.unsafe_get s i) land 0xc0 = 0x80 then n else n + 1) (i + 1) in
  go 0 0

(* here the order of fields does not count *)
let rec ordered (v : Bson.t) : Bson.t =
  Pace.step ();
  match v with
  | Document d -> Document (List.sort (fun (a, _) (b, _) -> String.compare a b) (List.map (fun (k, v) -> (k, ordered v)) d))
  | Array l -> Array (List.map ordered l)
  | v -> v

let unique l =
  let rec apart = function a :: (b :: _ as rest) -> (not (Bson.equal a b)) && apart rest | _ -> true in
  apart (Pace.sort Bson.compare (List.map ordered l))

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
  let on_array test = only is_array ~open_last:false (function Array l -> Pace.step (); test l | _ -> false) in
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
    let seen = Hashtbl.create 8 in
    let read (v : Bson.t) =
      match v with
      | String s -> if Hashtbl.mem seen s then invalid ("has a duplicate: " ^ s) else Hashtbl.add seen s (); s
      | _ -> wrong "an array of strings"
    in
    match v with Array [] -> invalid none | Array l -> List.map read l | _ -> wrong "an array of strings"
  in
  let names (v : Bson.t) =
    match v with String s -> [ s ] | Array _ -> strings ~none:"must name at least one type" v | _ -> wrong "either a string or an array of strings"
  in
  let aliases v = List.concat_map (fun s -> type_codes (String s)) (names v) in
  let one_of codes = Some (at ~open_last:false (fun v -> List.memq (type_code v) codes)) in
  let has name = let path = Path.parse name in fun v -> Path.exists path ~open_last:false ~missing:false anything v in
  (* Thousands of names can be asked for in a document of thousands of fields, so they are looked up together. Paths go their own way. *)
  let together tests =
    let names, paths = List.partition_map Fun.id tests in
    let paths = all paths in
    fun v ->
      let fields = Wide.of_fields (Bson.fields v) in
      List.for_all (fun (name, test) -> test (Wide.find fields name) v) names && paths v
  in
  let is_path name = Text.has name '.' and is_there = function Wide.At _ -> true | Nowhere -> false in
  let there name = if is_path name then Either.Right (has name) else Left (name, fun found _ -> is_there found) in
  let property (name, schema) =
    if is_path name then
      let path = Path.parse name and there = has name in
      let test = compile ~at:(fun ~open_last test v -> Path.exists path ~open_last ~missing:false test v) schema in
      Either.Right (fun v -> test v || not (there v))
    else let test = compile schema in Left (name, fun found _ -> match found with Wide.At (_, v) -> test v | Nowhere -> true)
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
      | "boolean" -> type_codes (String "bool")
      | ("number" | "string" | "object" | "array" | "null") as s -> type_codes (String s)
      | "integer" -> refuse 9 "$jsonSchema type 'integer' is not currently supported"
      | s -> refuse 2 "Unknown type name alias: %s" s
    in
    one_of (List.concat_map code (names arg))
  | "bsonType" -> one_of (aliases arg)
  | "pattern" -> ( match arg with String s -> let p = pattern Pattern.compile s in on_string (fun s -> Pattern.matches p s) | _ -> wrong "a string")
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
    | Document _ -> let test = compile arg in on_array (List.for_all (fun v -> Pace.step (); test v))
    | _ -> wrong "an array or an object")
  | "additionalItems" -> (
    let test = schema_or_bool () in
    match List.assoc_opt "items" given with
    | Some (Array known) -> let known = List.length known in on_array (fun l -> List.for_all test (List.filteri (fun i _ -> i >= known) l))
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
  | "required" -> on_object (together (List.map there (strings arg)))
  | "properties" -> on_object (together (List.map property (named ())))
  | "patternProperties" ->
    let tests = List.map (fun (k, s) -> (name_pattern k, compile s)) (named ()) in
    on_fields (List.for_all (fun (k, v) -> List.for_all (fun (p, test) -> Pace.step (); (not (Pattern.matches p k)) || test v) tests))
  | "additionalProperties" ->
    let test = schema_or_bool () in
    let of_ key = match List.assoc_opt key given with Some (Bson.Document d) -> d | _ -> [] in
    let known = Wide.of_fields (of_ "properties") and patterns = List.map (fun (k, _) -> name_pattern k) (of_ "patternProperties") in
    let is_known k = is_there (Wide.find known k) || List.exists (fun p -> Pace.step (); Pattern.matches p k) patterns in
    on_fields (List.for_all (fun (k, v) -> is_known k || test v))
  | "minProperties" -> let n = count () in on_fields (fun l -> List.compare_length_with l n >= 0)
  | "maxProperties" -> let n = count () in on_fields (fun l -> List.compare_length_with l n <= 0)
  | "dependencies" ->
    let then_ (v : Bson.t) =
      match v with Array _ -> together (List.map there (strings v)) | Document _ -> compile v | _ -> wrong "made of objects and arrays"
    in
    let one (k, v) =
      let test = then_ v in
      if is_path k then let there = has k in Either.Right (fun v -> (not (there v)) || test v) else Left (k, fun found v -> (not (is_there found)) || test v)
    in
    on_object (together (List.map one (named ())))
  | "allOf" -> Some (all (schemas ~at ()))
  | "anyOf" -> let l = schemas ~at () in Some (fun v -> List.exists (fun test -> test v) l)
  | "oneOf" -> let l = schemas ~at () in Some (fun v -> List.compare_length_with (List.filter (fun test -> test v) l) 1 = 0)
  | "not" -> let test = compile ~at arg in Some (fun v -> not (test v))
  | _ (* enum *) -> (
    match arg with
    | Array [] -> invalid "cannot be an empty array"
    | Array l ->
      if not (unique l) then invalid "cannot contain duplicate values";
      let is_one = Fold.among (List.map ordered l) in
      Some (at ~open_last:false (fun v -> is_one (ordered v)))
    | _ -> wrong "an array")

(* MongoDB has another number for these *)
and name_pattern k = try Pattern.compile k with Refused (_, why) -> refuse 2 "%s" why

let compile schema = compile schema

(* What asks about every field, or for how many there are, needs the whole document. *)
let rec reads (schema : Bson.t) =
  let each f l = List.fold_left (fun all it -> Option.bind all (fun all -> Option.map (List.rev_append all) (f it))) (Some []) l in
  let field name = if name = "" then None else Some [ Path.top name ] in
  let named : Bson.t -> _ = function String name -> field name | _ -> None in
  let keyword : string * Bson.t -> _ = function
    | "properties", Document fields -> each (fun (name, _) -> field name) fields
    | "required", Array names -> each named names
    | ("allOf" | "anyOf" | "oneOf"), Array schemas -> each reads schemas
    | "not", schema -> reads schema
    | ("title" | "description" | "type" | "bsonType"), _ -> Some []
    | _ -> None
  in
  match schema with Document given -> Option.map (List.sort_uniq String.compare) (each keyword given) | _ -> None
