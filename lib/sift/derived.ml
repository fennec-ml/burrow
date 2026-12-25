(* What follows from a shape by itself. *)

open Shape

let rec compare : type a. a shape -> a -> a -> int = fun shape x y ->
  match shape with
  | TString -> String.compare x y
  | TId -> String.compare x y
  | TInt -> Int.compare x y
  | TFloat _ -> Float.compare x y
  | TBool -> Bool.compare x y
  | TDate -> Int64.compare x y
  | TBson -> Bson.compare x y
  | TUnit -> 0
  | TList item -> List.compare (compare item) x y
  | TOption item -> Option.compare (compare item) x y
  | TMap item ->
    let entry (k, v) (l, w) = match String.compare k l with 0 -> compare item v w | n -> n in
    List.compare entry x y
  | TCheck (_, _, _, inner) -> compare inner x y
  | TNorm (_, inner) -> compare inner x y
  | TConv (to_inner, _, inner) -> compare inner (to_inner x) (to_inner y)
  | TCoerce inner -> compare inner x y
  | TLazy shape -> compare (Lazy.force shape) x y
  | TObj record -> compare_fields record.members x y
  | TVariant { cases; _ } -> compare_cases cases x y

and compare_fields : type r. r member list -> r -> r -> int = fun members x y ->
  match members with
  | [] -> 0
  | Member m :: others -> ( match compare m.field.item (m.get x) (m.get y) with 0 -> compare_fields others x y | n -> n)

and compare_cases : type r. r case list -> r -> r -> int = fun cases x y ->
  match cases with
  | [] -> invalid_arg "Sift.variant: no case has this value"
  | Case c :: others -> (
    match (c.project x, c.project y) with
    | Some x, Some y -> compare_fields c.body.members x y
    | Some _, None -> -1
    | None, Some _ -> 1
    | None, None -> compare_cases others x y)

let equal shape x y = compare shape x y = 0

let made of_inner v = match of_inner v with Ok v -> v | Error why -> invalid_arg ("Sift: a conversion does not take the value it is given: " ^ why)

(* A type that contains itself does so in a list or an option, which are empty here. *)
let rec default : type a. a shape -> a = function
  | TString -> ""
  | TId -> ""
  | TInt -> 0
  | TFloat _ -> 0.
  | TBool -> false
  | TDate -> 0L
  | TBson -> Null
  | TUnit -> ()
  | TList _ -> []
  | TMap _ -> []
  | TOption _ -> None
  | TCheck (_, _, _, inner) -> default inner
  | TNorm (f, inner) -> f (default inner)
  | TConv (_, of_inner, inner) -> made of_inner (default inner)
  | TCoerce inner -> default inner
  | TLazy shape -> default (Lazy.force shape)
  | TObj record -> default_record record
  | TVariant { cases = []; _ } -> invalid_arg "Sift.default: a variant without a case"
  | TVariant { cases = Case c :: _; _ } -> c.inject (default_record c.body)

and default_record : type r. r record_shape -> r = fun record ->
  let pull : type a. a field -> a = fun f -> match f.fallback with Some v -> v | None -> default f.item in
  record.build { pull }
