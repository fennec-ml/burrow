(* The lite edition has no pipelines, and so no last stage of one. *)

type how = unit
type t = { db : string option; into : string; how : how }

type target = {
  find : Bson.t -> Bson.t option;
  insert : Bson.t -> unit;
  replace : Bson.t -> Bson.t -> unit;
  clear : unit -> unit;
  unique : string list -> bool;
}

let split _ = Lite.without "pipelines"
let write _ _ _ = Lite.without "pipelines"
