(* From a value to a document. This never fails: whether a value is allowed is asked before. *)

open Shape

(* A text of 24 small hexadecimal digits is an ObjectId in the database, whose _ids would not be found by the text. *)
let is_object_id s =
  let rec digits i = i = 24 || (match String.unsafe_get s i with '0' .. '9' | 'a' .. 'f' -> digits (i + 1) | _ -> false) in
  String.length s = 24 && digits 0

let rec write : type a. a shape -> a -> Bson.t = fun shape v ->
  match shape with
  | TString -> String v
  | TInt -> Int v
  | TFloat _ -> Float v
  | TBool -> Bool v
  | TDate -> Date v
  | TId -> if is_object_id v then Object_id v else String v
  | TBson -> v
  | TUnit -> Null
  | TList item -> Array (List.map (fun v -> write item v) v)
  | TOption item -> ( match v with Some v -> write item v | None -> Null)
  | TMap item -> Document (List.map (fun (key, v) -> (key, write item v)) v)
  | TCheck (_, _, _, inner) -> write inner v
  | TNorm (f, inner) -> write inner (f v)
  | TConv (to_inner, _, inner) -> write inner (to_inner v)
  | TObj record -> Document (fields record.members v)
  | TVariant { tag; cases } ->
    let (Case c) = case_of cases v in
    Document ((tag, String c.name) :: fields c.body.members (Option.get (c.project v)))
  | TLazy shape -> write (Lazy.force shape) v
  | TCoerce inner -> write inner v

and fields : type r. r member list -> r -> (string * Bson.t) list = fun members v ->
  match members with
  | [] -> []
  | Member m :: others ->
    let field = m.get v in
    if m.omit field then fields others v
    else
      let b = write m.field.item field in
      (m.field.key, b) :: fields others v
