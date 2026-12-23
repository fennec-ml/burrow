type t = nativeint

external create : skip:int -> limit:int -> t = "burrow_sort_create"
external close : t -> unit = "burrow_sort_close" [@@noalloc]
external take : t -> Scan.t -> Query.Sorter.t -> unit = "burrow_sort_take"
external add : t -> Raw.t -> key:string -> unit = "burrow_sort_add"
external taken : t -> int = "burrow_sort_taken" [@@noalloc]
external at_end : t -> bool = "burrow_sort_ended" [@@noalloc]
external next : t -> most:int -> Raw.t list = "burrow_sort_next"

let take t scan test order =
  Scan.fill scan test;
  if Query.Sorter.collation order = None then take t scan order;
  Scan.items scan
