open Burrow
open Query

let both a b : Bson.t = if a = Bson.Document [] then b else Bson.doc [ ("$and", Array [ a; b ]) ]
let same keys (spec : Key.spec) = Bson.equal spec.keys keys

let index ?tx c (hint : Bson.t option) =
  let find is =
    match List.filter (fun (spec : Key.spec) -> is spec && not spec.hidden) (Option.to_list (Engine.on_id c) @ Engine.indexes ?tx c) with
    | [ spec ] -> Some spec
    | [] -> Refused.refuse 2 "hint provided does not correspond to an existing index"
    | several ->
      let names = String.concat " and " (List.map (fun (spec : Key.spec) -> spec.name) several) in
      Refused.refuse 27 "Hint matched multiple indexes, must hint by index name. Matched: %s" names
  in
  match hint with
  | None | Some (Document [] | Document (("$natural", _) :: _)) -> None
  | Some (String name) -> find (fun spec -> spec.name = name)
  | Some keys -> find (same keys)

let name ?tx c hint = Option.map (fun (spec : Key.spec) -> spec.name) (index ?tx c hint)

let keys cmd =
  let given name = match Bson.get cmd name with Some (Bson.Document (_ :: _) as key) -> Some key | _ -> None in
  let min = given "min" and max = given "max" in
  let names key = List.map fst (Bson.fields key) in
  if min <> None && max <> None && Option.map names min <> Option.map names max then Refused.refuse 51176 "min and max must have the same field names";
  (min, max)

let within ?tx c hint selector =
  if Option.is_some hint && Text_index.is_asked_in selector then Refused.refuse 2 "text and hint not allowed in same query";
  match index ?tx c hint with Some { kind = Wildcard; partial = Some (only, _); _ } -> both selector only | Some _ | None -> selector

let backwards what (v : Bson.t) =
  match Option.map Float.to_int (Bson.as_float v) with
  | Some 1 -> false
  | Some -1 -> true
  | _ -> Refused.refuse 2 "$natural %s cannot be set to a value other than -1 or 1." what

let is_natural = function Bson.Document (("$natural", _) :: _) -> true | _ -> false

let order (hint : Bson.t option) sort : Bson.t =
  let natural backwards = Bson.doc [ ("$natural", Int (if backwards then -1 else 1)) ] in
  match (sort, hint) with
  | Bson.Document [ ("$natural", v) ], (None | Some (Document [])) -> natural (backwards "sort" v)
  | Document [ ("$natural", v) ], Some hint when is_natural hint -> natural (backwards "sort" v)
  | Document [ ("$natural", _) ], Some _ -> Refused.refuse 2 "index hint not allowed with $natural sort order"
  | Document (("$natural", _) :: _), _ -> Refused.refuse 2 "$natural sort cannot be set to a value other than -1 or 1."
  | Document [], Some (Document (("$natural", v) :: _)) -> natural (backwards "hint" v)
  | sort, _ -> sort

let check (hint : Bson.t option) =
  match hint with
  | None | Some (String _ | Document _) -> ()
  | Some _ -> Refused.refuse 9 "Hint must be a string or an object"
