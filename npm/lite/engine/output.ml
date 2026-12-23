(* The lite edition has no pipelines, and so no last stage of one. *)

type how = unit
type t = { db : string option; into : string; how : how }

type target = {
  collation : Collation.t option;
  indexes : Key.spec list;
  insert : Bson.t -> unit;
  update : Matcher.t -> (Bson.t -> Bson.t) -> bool;
  clear : unit -> unit;
}

let read ?vars:_ _ _ = Lite.without "pipelines"
let write _ _ _ = Lite.without "pipelines"
