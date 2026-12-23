(* The lite edition has no pipelines, and so no last stage of one. *)

type merging = unit
type t = { db : string option; into : string; how : how }
and how = Anew of Bson.t option | Merged of merging

type target = {
  collation : Collation.t option;
  indexes : Key.spec list;
  insert : Bson.t -> unit;
  update : Matcher.t -> Modifier.t Lazy.t option -> bool;
}

let read ?vars:_ _ _ = Lite.without "pipelines"
type writing = Flow.sink

let merge_into _ _ = Lite.without "pipelines"
let write _ _ = Lite.without "pipelines"
