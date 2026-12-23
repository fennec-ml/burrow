type t = { key : int; key_size : int; at : int; size : int; sure : bool }

external find : Burrow_lmdb.txn -> Burrow_lmdb.dbi -> string -> t option = "burrow_raw_find"
external copy : int -> int -> string = "burrow_raw_copy"

let document t = copy t.at t.size
let key t = copy t.key t.key_size

external seed : int -> unit = "burrow_raw_seed" [@@noalloc]
external decode : string array -> int -> int -> string list option -> Bson.t = "burrow_raw_decode"
external decode_string : string array -> string -> string list option -> Bson.t = "burrow_raw_decode_string"

(* the names of fields that came by last, so that each is made once; the length has to be a power of two *)
let names = Array.make 2048 ""
let () = seed (Random.State.bits (Random.State.make_self_init ()))

(* C answers with null, which no document is, if it does not know better than Codec *)
let decode ?only t =
  match (decode names t.at t.size only, only) with
  | Null, None -> Codec.decode (document t)
  | Null, Some only -> Codec.decode_fields only (document t)
  | doc, _ -> doc

external decode_value : string array -> int -> int -> int -> Bson.t = "burrow_raw_decode_value"

(* Codec knows documents only *)
let as_field kind bytes =
  let n = String.length bytes + 7 in
  let b = Buffer.create n in
  Buffer.add_int32_le b (Int32.of_int n);
  Buffer.add_uint8 b kind;
  Buffer.add_char b '\000';
  Buffer.add_string b bytes;
  Buffer.add_char b '\000';
  Buffer.contents b

let value ~at ~size ~kind =
  match decode_value names at size kind with
  | Null when kind <> 0 -> ( match Codec.decode (as_field kind (copy at size)) with Document [ (_, v) ] -> v | _ -> Null)
  | v -> v

let decode_string s = match decode_string names s None with Null -> Codec.decode s | doc -> doc
