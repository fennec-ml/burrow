type t

(* What the entries of an index are made of: its fields, or none if they cannot be made here, whether it is sparse, what its cells
   are parts of, by what its texts go, and what the documents lie by. *)
type kind = Query.Key.field list * bool * Query.Cell.frame * Query.Collation.t option * Beside.ids

let kind ({ kind; fields; sparse; frame; collation; _ } : Query.Key.spec) ids : kind =
  match kind with
  | Ordered -> (fields, sparse, frame, collation, ids)
  (* a document without a place has no entry anyway *)
  | Sphere | Plane -> (fields, false, frame, collation, ids)
  | _ -> ([], false, frame, None, ids)

external create : unit -> t = "burrow_filling_create"
external clear : t -> unit = "burrow_filling_clear" [@@noalloc]
external count : t -> int = "burrow_filling_count" [@@noalloc]
external keep : t -> int -> unit = "burrow_filling_keep" [@@noalloc]
external bytes : t -> int = "burrow_filling_bytes" [@@noalloc]
external take : t -> Scan.t -> kind -> int -> int = "burrow_filling_take"
external add : t -> key:string -> id:string -> beside:string -> unit = "burrow_filling_add"
(* which only C makes *)
type some_taken = Nothing | Part | All [@@warning "-unused-constructor"]

external take_new : t -> kind -> id:string -> string -> some_taken = "burrow_filling_take_new" [@@noalloc]
external take_rows : t -> kind -> id:string -> common:string -> string -> bool = "burrow_filling_take_rows" [@@noalloc]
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

let take_new t (spec : Query.Key.spec) ids ~id encoded =
  let kind = kind spec ids in
  let rec go () = match take_new t kind ~id encoded with Nothing -> false | Part -> go () | All -> true in
  spec.partial = None && go ()

let take_rows t (spec : Query.Key.spec) ~id ~common rows = spec.partial = None && take_rows t (kind spec Rows) ~id ~common rows

let take t scan (spec : Query.Key.spec) ids =
  Scan.fill scan (Option.map (fun (_, selector) -> Raw.test selector) spec.partial);
  let kind = kind spec ids in
  let rec go from = match take t scan kind from with -1 -> Scan.items scan | from -> go from in
  go 0
