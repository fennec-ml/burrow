type t
type findings = { missing : int; extra : int; wrong : int; notes : int; first : string; over : bool }

external make : Query.Path.t array -> t = "burrow_blocks_make"
external note : t -> string -> string = "burrow_blocks_note"
external note_of : t -> Raw.t -> string = "burrow_blocks_note_of"
external notes : Burrow_lmdb.txn -> Burrow_lmdb.dbi -> int = "burrow_blocks_notes"
external asking : Burrow_lmdb.txn -> Burrow_lmdb.dbi -> fields:int -> int array = "burrow_blocks_asking"
external pack : t -> Burrow_lmdb.txn -> Burrow_lmdb.dbi -> most:int -> bool = "burrow_blocks_pack"
external gather : t -> Burrow_lmdb.txn -> documents:Burrow_lmdb.dbi -> string -> bool = "burrow_blocks_gather"
external last : t -> string = "burrow_blocks_last"
external put : t -> Burrow_lmdb.txn -> Burrow_lmdb.dbi -> bool = "burrow_blocks_put"
external check : t -> Burrow_lmdb.txn -> Burrow_lmdb.dbi -> documents:Burrow_lmdb.dbi -> string -> findings = "burrow_blocks_check"

let numbers paths = Array.map (fun path -> Option.value ~default:(-1) (Array.find_index (fun its -> Query.Path.compare its path = 0) paths))
let noted key = "n" ^ key
let gone = ""
