type t

external create : unit -> t = "burrow_filling_create"
external clear : t -> unit = "burrow_filling_clear" [@@noalloc]
external count : t -> int = "burrow_filling_count" [@@noalloc]
external keep : t -> int -> unit = "burrow_filling_keep" [@@noalloc]
external bytes : t -> int = "burrow_filling_bytes" [@@noalloc]
external take : t -> Scan.t -> Query.Key.field list -> sparse:bool -> Query.Cell.frame -> unit = "burrow_filling_take"
external add : t -> key:string -> id:string -> unit = "burrow_filling_add"
external last : t -> string = "burrow_filling_last"
external arrays : t -> int -> int list = "burrow_filling_arrays"
external leave_out : t -> string -> unit = "burrow_filling_leave_out"
external left_out : t -> string list = "burrow_filling_left_out"
external put_aside : t -> dir:string -> unit = "burrow_filling_put_aside"
external arrange : t -> dir:string -> unit = "burrow_filling_arrange"

type next = Done | More | Twice

external put : t -> Burrow_lmdb.txn -> Burrow_lmdb.dbi -> unique:bool -> next = "burrow_filling_put"
external now : t -> string * string = "burrow_filling_now"

let take t scan (spec : Query.Key.spec) =
  Scan.fill scan (Option.map (fun (_, selector) -> Query.Matcher.test selector) spec.partial);
  let is_place = spec.kind = Sphere || spec.kind = Plane in
  take t scan (if spec.kind = Ordered || is_place then spec.fields else []) ~sparse:(spec.sparse && not is_place) spec.frame;
  Scan.items scan
