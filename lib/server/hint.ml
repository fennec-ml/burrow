open Burrow
open Query

(* a document that has none of the fields is not in a sparse index *)
let in_sparse (spec : Key.spec) : Bson.t =
  match List.map (fun (f : Key.field) -> Bson.doc [ (f.name, Bson.doc [ ("$exists", Bson.bool true) ]) ]) spec.fields with
  | [ only ] -> only
  | several -> Bson.doc [ ("$or", Array several) ]

let both a b : Bson.t = if a = Bson.Document [] then b else Bson.doc [ ("$and", Array [ a; b ]) ]
let same keys (spec : Key.spec) = Bson.equal spec.keys keys
let ids = Key.spec ~unique:true ~name:"_id_" (Bson.doc [ ("_id", Int 1) ])

let within ?tx c (hint : Bson.t option) selector =
  let of_index is =
    if is ids then selector
    else
      match List.find_opt is (Engine.indexes ?tx c) with
      | None -> Refused.refuse 2 "hint provided does not correspond to an existing index"
      | Some { partial = Some (only, _); _ } -> both selector only
      | Some ({ sparse = true; _ } as spec) -> both selector (in_sparse spec)
      | Some _ -> selector
  in
  match hint with
  | None | Some (Document [] | Document (("$natural", _) :: _)) -> selector
  | Some (String name) -> of_index (fun spec -> spec.name = name)
  | Some keys -> of_index (same keys)

let backwards what (v : Bson.t) =
  match Option.map Float.to_int (Bson.as_float v) with
  | Some 1 -> false
  | Some -1 -> true
  | _ -> Refused.refuse 2 "$natural %s cannot be set to a value other than -1 or 1." what

(* Documents lie in the order of their ids. *)
let order (hint : Bson.t option) sort : Bson.t =
  let natural = function true -> Bson.doc [ ("_id", Int (-1)) ] | false -> Bson.Document [] in
  match (sort, hint) with
  | Bson.Document [ ("$natural", v) ], (None | Some (Document [] | Document (("$natural", _) :: _))) -> natural (backwards "sort" v)
  | Document [ ("$natural", _) ], Some _ -> Refused.refuse 2 "index hint not allowed with $natural sort order"
  | Document (("$natural", _) :: _), _ -> Refused.refuse 2 "$natural sort cannot be set to a value other than -1 or 1."
  | Document [], Some (Document (("$natural", v) :: _)) -> natural (backwards "hint" v)
  | sort, _ -> sort

let check (hint : Bson.t option) =
  match hint with
  | None | Some (String _ | Document _) -> ()
  | Some _ -> Refused.refuse 9 "Hint must be a string or an object"
