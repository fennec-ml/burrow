type way = { records : Burrow_lmdb.dbi; entries : Burrow_lmdb.dbi option }

(* As many as one call finds, from this key on, and behind this entry of it if that is not empty. It counts them for each key, and says where the next call goes
   on. *)
external some : Burrow_lmdb.txn -> way -> string array -> int array -> int * string -> Raw.t list * (int * string) = "burrow_keyed_some"

let rec split n found into = match found with raw :: rest when n > 0 -> split (n - 1) rest (raw :: into) | _ -> (List.rev into, found)

let find txn way ~pace ~most ~goes_on keys =
  let n = Array.length keys in
  let counts = Array.make n 0 in
  (* [last] is the key that is found to its end, although there is enough *)
  let rec go found bytes ~last ((at, behind) as place) =
    let enough = bytes > most in
    if at = n || (enough && at <> last && (last >= 0 || behind = "" || not (goes_on at))) then (List.concat (List.rev found), at)
    else begin
      pace ();
      let some, place = some txn way keys counts place in
      go (some :: found) (List.fold_left (fun bytes (raw : Raw.t) -> bytes + raw.size) bytes some) ~last:(if enough then at else last) place
    end
  in
  let found, whole = go [] 0 ~last:(-1) (0, "") in
  let left = ref found in
  Array.init whole (fun i -> let its, rest = split counts.(i) !left [] in left := rest; its)
