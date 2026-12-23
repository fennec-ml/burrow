type t = { document : Bson.t; key : string -> string; plain : string }

let languages = ref (fun _ -> Refused.refuse 72 "there are no collations here: call Burrow_system.install")
let of_bson : Bson.t -> t option = function Document [ ("locale", String "simple") ] -> None | spec -> !languages spec
let to_bson t = t.document

let rec has_text : Bson.t -> bool = function
  | String _ | Symbol _ -> true
  | Array l -> List.exists has_text l
  | Document fields -> List.exists (fun (_, v) -> has_text v) fields
  | _ -> false

let rec replaced ~symbols t (v : Bson.t) : Bson.t =
  match v with
  | String s -> String (t.key s)
  | Symbol s when symbols -> Symbol (t.key s)
  | Array (_ :: _ as l) -> Array (List.map (replaced ~symbols t) l)
  | Document fields -> Document (List.map (fun (name, v) -> (name, replaced ~symbols t v)) fields)
  | _ -> v

let value by v = match by with None -> v | Some t -> replaced ~symbols:true t v
let values by l = if Option.is_none by then l else List.map (value by) l
let entry by v = match by with None -> v | Some t -> replaced ~symbols:false t v
let compare = function None -> Bson.compare | by -> fun a b -> Bson.compare (value by a) (value by b)
let same a b = match (a, b) with None, None -> true | Some a, Some b -> a == b || Bson.same a.document b.document | _ -> false
