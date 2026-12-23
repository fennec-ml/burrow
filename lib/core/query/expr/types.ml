open Term

let find : string -> (call -> t) option = function
  | "$type" -> Some (unary (fun _ v -> str (kind v)))
  | "$isNumber" -> Some (unary (fun _ v -> bool (Num.is_number v)))
  | "$bsonSize" -> Some (unary_or_null (fun op v -> match v with Document _ -> int (Codec.length v) | v -> needs 31393 op "an object" v))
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
