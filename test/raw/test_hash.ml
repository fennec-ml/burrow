(* A group is found by the hash of its key, and then by the key. *)
open Support

external hash : string -> int = "burrow_test_hash"
external is_same : string -> string -> bool = "burrow_test_is_same_key"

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
