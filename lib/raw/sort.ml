type t = nativeint

external create : wanted:int -> t = "burrow_sort_create"
external close : t -> unit = "burrow_sort_close" [@@noalloc]
external take : t -> Scan.t -> Query.Selector.test option -> Query.Sorter.t -> most:int -> unit = "burrow_sort_take"
external is_full : t -> Scan.t -> bool = "burrow_sort_full" [@@noalloc]
external give : t -> Raw.t -> Query.Sorter.t -> bool = "burrow_sort_give"
external add : t -> Raw.t -> key:string -> unit = "burrow_sort_add"
external taken : t -> int = "burrow_sort_taken" [@@noalloc]
external sure : t -> int = "burrow_sort_sure" [@@noalloc]
external fetched : t -> int = "burrow_sort_fetched" [@@noalloc]
external at_end : t -> bool = "burrow_sort_ended" [@@noalloc]
external skip : t -> most:int -> int = "burrow_sort_skip"
external next : t -> Query.Selector.test option -> most:int -> steps:int -> only_keys:bool -> Raw.t list = "burrow_sort_next"

let take ?(most = max_int) t scan test order =
  take t scan test order ~most;
  Scan.items scan

let next ?(only_keys = false) ?(steps = max_int) t test ~most = next t test ~most ~steps ~only_keys
