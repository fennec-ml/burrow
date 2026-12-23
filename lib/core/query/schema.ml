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

(* Such a test is written out, [fun v -> f x v] and not [f x], and makes no functions when it runs: in JavaScript both are slow. *)
type test = Bson.t -> bool

let anything (_ : Bson.t) = true

let rec every tests v = match tests with [] -> true | test :: rest -> test v && every rest v
let all = function [] -> anything | [ test ] -> test | tests -> fun v -> every tests v
