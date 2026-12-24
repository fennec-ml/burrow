type packed = { rows : int; columns : string; common : (string * string) option }
type area = nativeint

external append : string -> rows:int -> string list -> string = "burrow_columns_append"
external area : unit -> area = "burrow_columns_open"
external close : area -> unit = "burrow_columns_close" [@@noalloc]
external documents : area -> Raw.t -> packed -> string list option -> Query.Selector.test option -> Raw.t list = "burrow_columns_documents"

external rows : string -> rows:int -> string list option -> string = "burrow_columns_rows"

(* C goes through the names for each column. If they are very many it is faster to read all of them. *)
let few only = Option.bind only (fun names -> if List.compare_length_with names 64 > 0 then None else only)
let documents area raw packed ?only test = documents area raw packed (few only) test
let rows ?only columns ~rows:n = rows columns ~rows:n (few only)
