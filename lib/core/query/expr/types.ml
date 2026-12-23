open Term

(* the bytes that BSON takes for it *)
let bson_size v =
  let rec document d = List.fold_left (fun n (name, v) -> n + 2 + String.length name + size v) 5 d
  and size : Bson.t -> int = function
    | Null | Min_key | Max_key -> 0
    | Bool _ -> 1
    | Int n when Bson.is_int32 n -> 4
    | Int _ | Int64 _ | Float _ | Date _ | Timestamp _ -> 8
    | Object_id _ -> 12
    | Decimal128 _ -> 16
    | String s | Symbol s | Code s -> 5 + String.length s
    | Regex { pattern; options } -> 2 + String.length pattern + String.length options
    | Binary { subtype; data } -> 5 + String.length (Notation.stored subtype data)
    | Code_with_scope (s, d) -> 9 + String.length s + document d
    | Document d -> document d
    | Array l -> document (List.mapi (fun i v -> (string_of_int i, v)) l)
  in
  size v

let find : string -> (call -> t) option = function
  | "$type" -> Some (unary (fun _ v -> str (kind v)))
  | "$isNumber" -> Some (unary (fun _ v -> bool (Num.is_number v)))
  | "$bsonSize" -> Some (unary_or_null (fun op v -> match v with Document _ -> int (bson_size v) | v -> needs 31393 op "an object" v))
  | "$binarySize" ->
    Some
      (unary_or_null (fun op v ->
           match v with
           | String s -> int (String.length s)
           | Binary { subtype; data } -> int (String.length (Notation.stored subtype data))
           | v -> needs 51276 op "a string or binary data" v))
  | "$subtype" ->
    Some (unary_or_null (fun op v -> match v with Binary { subtype; _ } -> int subtype | v -> needs 10389300 op "binary data" v))
  | _ -> None
