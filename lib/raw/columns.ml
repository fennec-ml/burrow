type packed = { rows : int; columns : string; common : (string * string) option }
type area = nativeint

external append : string -> rows:int -> string list -> string = "burrow_columns_append"
external area : unit -> area = "burrow_columns_open"
external close : area -> unit = "burrow_columns_close" [@@noalloc]
external documents : area -> Raw.t -> packed -> string list option -> Query.Selector.test option -> Raw.t list = "burrow_columns_documents"

let documents area raw packed ?only test = documents area raw packed only test
