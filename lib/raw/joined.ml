type t = nativeint
type how = All | Each | Each_or_none
type row = Found of Raw.t * Raw.t list | Made of string list
type made = Rows of Raw.t list | Odd of int

external create : unit -> t = "burrow_joined_create"
external close : t -> unit = "burrow_joined_close" [@@noalloc]
external put : t -> string -> how -> row list -> made = "burrow_joined_put"
