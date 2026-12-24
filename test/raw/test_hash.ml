(* A group is found by the hash of its key, and then by the key. *)
open Support

external hash : string -> int = "burrow_test_hash"
external is_same : string -> string -> bool = "burrow_test_is_same_key"
external hash_number : Obj.t -> int = "burrow_test_hash_number"
external is_same_number : Obj.t -> Obj.t -> bool = "burrow_test_is_same_number"

let%test_unit "every byte of a key counts, and none behind it is read" =
  Random.init 31;
  for size = 0 to 300 do
    let key = String.init size (fun _ -> Char.chr (Random.int 256)) in
    let differs what other = if hash other = hash key || is_same other key then fail (Printf.sprintf "%s does not count in one of %d" what size) in
    check "it is itself" (is_same key key);
    for at = 0 to size - 1 do
      differs (Printf.sprintf "byte %d" at) (String.mapi (fun i c -> if i = at then Char.chr (Char.code c lxor (1 lsl Random.int 8)) else c) key)
    done;
    differs "the length" (key ^ "\000")
  done

let number (v : Bson.t) =
  match v with Decimal128 _ -> Obj.repr (Codec.decimal_bytes (Bson.decimal v)) | Float f -> Obj.repr f | v -> Obj.repr (Query.Num.long v)

let%test_unit "numbers that are as much are one key, with any type and any zeros, and others are not" =
  Random.init 32;
  let zeros (v : Bson.t) =
    match Bson.decimal v with
    | Finite { neg; digits; exp } -> let more = Random.int 5 in Random_numbers.decimal (Decimal.make ~neg ~digits:(digits ^ String.make more '0') ~exp:(exp - more) ())
    | _ -> v
  in
  let equal = ref 0 in
  for _ = 1 to 300_000 do
    let a, b =
      match Random.int 4 with
      | 0 -> Random_numbers.pair ()
      | 1 -> let a, b = Random_numbers.decimals () in Random_numbers.(decimal a, decimal b)
      | 2 -> let n = Random_numbers.whole () in (Bson.Int64 n, zeros (Random_numbers.decimal (Decimal.of_int64 n)))
      | _ -> let a = Random_numbers.(decimal (any_decimal ())) in (a, zeros a)
    in
    let same = Bson.compare a b = 0 and x = number a and y = number b in
    if same then incr equal;
    if is_same_number x y <> same || (hash_number x = hash_number y) <> same then fail (Printf.sprintf "%s and %s" (Bson.to_string a) (Bson.to_string b))
  done;
  check (Printf.sprintf "%d of them were as much" !equal) (!equal > 100_000 && !equal < 230_000)

(* a double has no room for their last digits *)
let%test_unit "long numbers that follow one another have hashes of their own" =
  let hashes = Hashtbl.create 100_000 in
  for n = 1 to 100_000 do
    Hashtbl.replace hashes (hash_number (number (Decimal128 (Printf.sprintf "73915028460000%06d.5" n)))) ()
  done;
  check (Printf.sprintf "%d hashes" (Hashtbl.length hashes)) (Hashtbl.length hashes = 100_000)
