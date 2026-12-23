type t

(* What the entries of an index are made of: its fields, or none if they cannot be made here, whether it is sparse, what its cells
   are parts of, and by what its texts go. *)
type kind = Query.Key.field list * bool * Query.Cell.frame * Query.Collation.t option

let kind ({ kind; fields; sparse; frame; collation; _ } : Query.Key.spec) : kind =
  match kind with
  | Ordered -> (fields, sparse, frame, collation)
  (* a document without a place has no entry anyway *)
  | Sphere | Plane -> (fields, false, frame, collation)
  | _ -> ([], false, frame, None)

external create : unit -> t = "burrow_filling_create"
external clear : t -> unit = "burrow_filling_clear" [@@noalloc]
external count : t -> int = "burrow_filling_count" [@@noalloc]
external keep : t -> int -> unit = "burrow_filling_keep" [@@noalloc]
external bytes : t -> int = "burrow_filling_bytes" [@@noalloc]
external take : t -> Scan.t -> kind -> unit = "burrow_filling_take"
external add : t -> key:string -> id:string -> unit = "burrow_filling_add"
external take_new : t -> kind -> id:string -> string -> bool = "burrow_filling_take_new" [@@noalloc]
external taken : t -> int = "burrow_filling_taken" [@@noalloc]
external back : t -> unit = "burrow_filling_back" [@@noalloc]
external lose : t -> key:string -> id:string -> unit = "burrow_filling_lose"
external last : t -> string = "burrow_filling_last"
external arrays : t -> int -> int list = "burrow_filling_arrays"
external leave_out : t -> string -> unit = "burrow_filling_leave_out"
external left_out : t -> string list = "burrow_filling_left_out"
external put_aside : t -> dir:string -> unit = "burrow_filling_put_aside"
external arrange : t -> dir:string -> unit = "burrow_filling_arrange"

type next = Done | More | Twice

external put : t -> Burrow_lmdb.txn -> Burrow_lmdb.dbi -> unique:bool -> next = "burrow_filling_put"
external now : t -> string * string = "burrow_filling_now"
external put_down : t -> Burrow_lmdb.txn -> Burrow_lmdb.dbi -> unit = "burrow_filling_put_down"

let take_new t (spec : Query.Key.spec) ~id encoded = spec.partial = None && take_new t (kind spec) ~id encoded

let take t scan (spec : Query.Key.spec) =
  Scan.fill scan (Option.map (fun (_, selector) -> Raw.test selector) spec.partial);
  take t scan (kind spec);
  Scan.items scan
