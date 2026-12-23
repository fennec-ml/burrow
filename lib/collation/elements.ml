type t = { mutable bytes : Bytes.t; mutable length : int }

let create n = { bytes = Bytes.create (8 * n); length = 0 }
let copy t = { t with bytes = Bytes.copy t.bytes }
let length t = t.length

(* the end of [n] more, for which there is room then *)
let room t n =
  let at = t.length in
  if (at + n) * 8 > Bytes.length t.bytes then t.bytes <- Bytes.extend t.bytes 0 (Bytes.length t.bytes + (8 * n));
  t.length <- at + n;
  at

let set t i primary weights =
  Bytes.set_int32_be t.bytes (8 * i) (Int32.of_int primary);
  Bytes.set_int32_be t.bytes ((8 * i) + 4) (Int32.of_int weights)

let add t primary weights = set t (room t 1) primary weights

let append t from ~at ~count =
  let to_ = room t count in
  Bytes.blit from.bytes (8 * at) t.bytes (8 * to_) (8 * count)

let primary t i = Int32.to_int (Bytes.get_int32_be t.bytes (8 * i)) land 0xffffffff
let weights t i = Int32.to_int (Bytes.get_int32_be t.bytes ((8 * i) + 4)) land 0xffffffff
let to_list t = List.init t.length (fun i -> (primary t i, weights t i))
let secondary t i = Bytes.get_uint16_be t.bytes ((8 * i) + 4)
let tertiary t i = Bytes.get_uint16_be t.bytes ((8 * i) + 6)
let common = 0x05000500
