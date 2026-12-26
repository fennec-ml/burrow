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

let%test_unit "nothing is noted twice, and what is not kept is asked of the document" =
  let t = make (Array.map Query.Path.parse [| "a"; "x.y" |]) in
  let note doc = note t (Codec.encode (Bson.doc doc)) in
  let a = ("a", Bson.Int 1) and x v = ("x", v) and y v = Bson.doc [ ("y", v) ] in
  Hunt_unit.check "of other fields nothing is said" (note [ a; ("b", Bson.Int 1) ] = note [ ("b", Bson.Int 2); a ]);
  Hunt_unit.check "but of these" (note [ a ] <> note [ ("a", Bson.Int 2) ] && note [ a ] <> note [ ("a", Bson.Float 1.) ]);
  let long n = Bson.str (String.make n 'l') in
  Hunt_unit.check "long texts are all the same" (note [ ("a", long 1001) ] = note [ ("a", long 5000) ] && note [ ("a", long 900) ] <> note [ ("a", long 901) ]);
  Hunt_unit.check "and those with an array on the way" (note [ x (Bson.array [ y (Bson.Int 1) ]) ] = note [ x (Bson.array [ y (Bson.Int 2) ]) ]);
  Hunt_unit.check "one that has nothing is still there" (note [] <> gone)
