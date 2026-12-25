type t = { most : int; mutable documents : int; mutable bytes : int }

exception Too_much

let make ?(most = max_int) () = { most; documents = 0; bytes = 0 }
let fits t = t.bytes <= t.most
let check t = if not (fits t) then raise_notrace Too_much
let also t bytes = t.bytes <- t.bytes + bytes; check t

(* A field is an element of a list and a pair. Its name is shared with others. *)
let rec size : Bson.t -> int = function
  | Document fields -> List.fold_left (fun n (_, v) -> n + 48 + size v) 16 fields
  | Array l -> List.fold_left (fun n v -> n + 24 + size v) 16 l
  | String s | Symbol s | Code s | Decimal128 s | Object_id s -> 32 + String.length s
  | Binary { data; _ } -> 56 + String.length data
  | Code_with_scope (s, scope) -> 48 + String.length s + size (Document scope)
  | Regex { pattern; options } -> 72 + String.length pattern + String.length options
  | Null | Min_key | Max_key -> 0
  | Bool _ | Int _ | Int64 _ | Float _ | Date _ | Timestamp _ -> 32

(* The first ones, and then one of eight. It is not each eighth, for they can be of several kinds in turns. *)
let add t doc =
  let n = t.documents in
  t.documents <- n + 1;
  if n < 16 then t.bytes <- t.bytes + size doc else if n * 40503 land 0xffff < 0x2000 then t.bytes <- t.bytes + (8 * size doc)
