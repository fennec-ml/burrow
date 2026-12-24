type t = nativeint
type range = Query.Plan.range = { lo : string; hi : string option }
type place = Query.Plan.place = { frame : Query.Cell.frame; areas : Query.Area.t list }
type value = Query.Plan.value = { turned : bool; within : range list; place : place option }
type run = { table : Burrow_lmdb.dbi; index : bool; prefix : int; ranges : (range * bool) list; values : value list; inside : value list; turns : bool list }
type key = { turned : bool list; fields : (int * bool) list; is_whole : bool; leads : int; before : int }
type part = { backwards : bool; runs : run list; certain : bool; key : key option }
type once = Never | If_several | Always
type how = { once : once; each : int; nulls : int; whole : int }

type trial = { read : int; fit : int; all : int }

external open_ : Burrow_lmdb.txn -> records:Burrow_lmdb.dbi -> how -> at_once:int -> part list -> t = "burrow_scan_open"
external try_ : t -> steps:int -> trial = "burrow_scan_try"
external close : t -> unit = "burrow_scan_close" [@@noalloc]
external at_end : t -> bool = "burrow_scan_ended" [@@noalloc]
external documents : t -> int = "burrow_scan_documents" [@@noalloc]
external spent : t -> int = "burrow_scan_spent" [@@noalloc]
external passed : t -> int array = "burrow_scan_passed"
external next : t -> Query.Selector.test option -> int -> int -> int = "burrow_scan_next"
external count : t -> Query.Selector.test option -> int = "burrow_scan_count"
external skip : t -> most:int -> int = "burrow_scan_skip"
external items : t -> Raw.t list = "burrow_scan_items"
external admits : value list -> whole:int -> string -> id:string -> bool = "burrow_scan_admits"
type way

external nowhere : unit -> way = "burrow_scan_nowhere"
external estimate : Burrow_lmdb.txn -> Burrow_lmdb.dbi -> string -> string option -> way -> int = "burrow_scan_estimate"
external go_on : t -> way -> unit = "burrow_scan_go_on" [@@noalloc]
external behind : string -> int -> bool -> int = "burrow_scan_behind" [@@noalloc]

let fill ?(steps = max_int) ?(most = max_int) t test = ignore (next t test most steps)
let next ?(steps = max_int) t test ~most = if next t test most steps = 0 then [] else items t
let count t test = let sure = count t test in (sure, items t)
let estimate txn table { lo; hi } way = estimate txn table lo hi way

let ends key ~turned =
  let rec go at = function down :: rest -> ( match behind key at down with -1 -> [] | at -> at :: go at rest) | [] -> [] in
  go 0 turned
