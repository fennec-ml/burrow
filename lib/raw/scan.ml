type t = nativeint
type range = Query.Plan.range = { lo : string; hi : string option }
type run = Query.Plan.run = { prefix : int; ranges : range list }
type part = { table : Burrow_lmdb.dbi; entries : bool; backwards : bool; runs : run list }

external open_ : Burrow_lmdb.txn -> records:Burrow_lmdb.dbi -> once:bool -> at_once:int -> part list -> t = "burrow_scan_open"
external close : t -> unit = "burrow_scan_close" [@@noalloc]
external at_end : t -> bool = "burrow_scan_ended" [@@noalloc]
external next : t -> Query.Matcher.test option -> int -> int = "burrow_scan_next"
external count : t -> Query.Matcher.test option -> int = "burrow_scan_count"
external skip : t -> most:int -> int = "burrow_scan_skip"
external items : t -> Raw.t list = "burrow_scan_items"
external passed : t -> int array = "burrow_scan_passed"

let fill t test = ignore (next t test max_int)
let next t test ~most = if next t test most = 0 then [] else items t
let count t test = let sure = count t test in (sure, items t)
