(* The lite edition has no pipelines. *)

type t = unit
type stage = Pipeline.stage
type by_value = Pipeline.by_value = { at_once : unit -> int; find : Bson.t list list -> Bson.t list option list }
type host = Pipeline.host = {
  run : vars:Vars.t -> string -> ?asked:string list -> Bson.t list -> Pipeline.t -> Flow.sink -> unit;
  by_value : vars:Vars.t -> string -> at:string -> ?asked:string list -> Bson.t list -> by_value option;
  indexes : string -> Key.spec list;
  view : string -> Bson.t list;
  pace : (unit -> unit) option;
}

type find = Pipeline.find = { selector : Bson.t; sort : Bson.t; skip : int; limit : int option }

let none () = Lite.without "pipelines"
let compile ?vars:_ ?indexes:_ ?from:_ ?view:_ ?behind:_ ?wanted:_ _ = none ()

let nobody =
  { run = (fun ~vars:_ _ ?asked:_ _ _ _ -> none ());
    by_value = (fun ~vars:_ _ ~at:_ ?asked:_ _ -> none ());
    indexes = (fun _ -> []);
    view = (fun _ -> []);
    pace = None }

let among _ = nobody
let run ?most:_ ?host:_ ?into:_ () _ = none ()
let inside _ = none ()
let apart _ = none ()
let looked_for _ _ = none ()
let who_has _ _ = none ()
let others _ = none ()
let documents ?vars:_ _ = none ()
let output () = none ()
let split ?host:_ ?conditions:_ () = none ()
let part ?asked:_ ?after:_ ~vars:_ _ = none ()
let of_find ?sort:_ ?skip:_ ?limit:_ ?fields:_ _ = none ()
let scored () = none ()
let beside () = none ()
let is_empty () = none ()
let copied () = none ()
let condition () = none ()
let is_near () = none ()
let is_by_text () = none ()
let check_measurements ~is_measured:_ () = none ()
let paths () = none ()
let fields () = none ()
let grouping () = none ()
let single () _ = none ()

type facets = { parts : (string * t) list; some : bool list -> t; behind : t; steady : bool }

let facets ~vars:_ ~find:_ () = none ()
let of_facets _ = none ()
let up_to_facet t = t
let start ?host:_ () = none ()
let minds_order ~sorted:_ () = none ()
let counted () = none ()
let sampled () = none ()
let goes_one_by_one () = none ()
let counting () = none ()
