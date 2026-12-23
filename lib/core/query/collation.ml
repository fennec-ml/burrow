type t = { document : Bson.t; key : string -> string; letters : string array }

let languages = ref (fun ~of_collection:_ _ -> Refused.refuse 72 "there are no collations here: call Burrow_system.install")
let read ~of_collection : Bson.t -> t option = function Document [ ("locale", String "simple") ] -> None | spec -> !languages ~of_collection spec
let of_bson = read ~of_collection:false
let of_collection = read ~of_collection:true
let to_bson t = t.document

let rec has_text : Bson.t -> bool = function
  | String _ | Symbol _ -> true
  | Array l -> Pace.step (); List.exists has_text l
  | Document fields -> Pace.step (); List.exists (fun (_, v) -> has_text v) fields
  | _ -> false

let rec replaced symbol t (v : Bson.t) : Bson.t =
  match v with
  | String s -> String (t.key s)
  | Symbol s -> symbol s
  | Array (_ :: _ as l) -> Pace.step (); Array (List.map (replaced symbol t) l)
  | Document fields -> Pace.step (); Document (List.map (fun (name, v) -> (name, replaced symbol t v)) fields)
  | _ -> v

let itself s = Bson.Symbol s
let refused s = Refused.refuse 201 "Cannot index type Symbol with a collation: %S" s
let value by v = match by with None -> v | Some t -> replaced (fun s -> Symbol (t.key s)) t v
let values by l = if Option.is_none by then l else List.map (value by) l
let sorted by v = match by with None -> v | Some t -> replaced itself t v
let entry by v = match by with None -> v | Some t -> replaced refused t v
let compare = function None -> Bson.compare | by -> fun a b -> Bson.compare (value by a) (value by b)
let same a b = match (a, b) with None, None -> true | Some a, Some b -> a == b || Bson.same a.document b.document | _ -> false
