(* The keys that C makes are those of Key_codec, and it finds where one ends. *)
open Support

external key : Query.Collation.t option -> string -> string option = "burrow_test_key"
external behind : string -> int -> bool -> int = "burrow_test_behind"

let hex s = String.concat " " (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq s)))

(* what C leaves to OCaml: code with a scope wherever it is, and symbols and long texts under a collation *)
let rec is_left ~collated : Bson.t -> bool = function
  | Code_with_scope _ -> true
  | Symbol _ -> collated
  | Array l -> List.exists (is_left ~collated) l
  | Document d -> List.exists (fun (_, v) -> is_left ~collated v) d
  | _ -> false

let made = ref 0

let same_key ?collation v =
  let entry = match v with _ when is_left ~collated:(collation <> None) v -> None | v -> Some (Query.Key_codec.encode (Query.Collation.entry collation v)) in
  match (key collation (Codec.encode (d [ ("v", v) ])), entry) with
  | Some c, Some ocaml when c = ocaml -> incr made
  (* it may not have looked up the letters yet *)
  | None, _ when entry = None || collation <> None -> ()
  | c, _ -> fail (Printf.sprintf "%s is %s, and in C %s" (show v) (Option.fold ~none:"for OCaml" ~some:hex entry) (Option.fold ~none:"nothing" ~some:hex c))

let%test_unit "any value" =
  Random.init 21;
  for _ = 1 to 60_000 do same_key (Random_bson.value 2) done;
  for _ = 1 to 200_000 do let a, b = Random_numbers.pair () in same_key a; same_key b done;
  for _ = 1 to 200_000 do same_key (Random_numbers.decimal (Random_numbers.any_decimal ())) done;
  check (Printf.sprintf "C has made %d of them" !made) (!made > 600_000)

let%test_unit "any value under a collation" =
  Random.init 22;
  made := 0;
  let all = List.map (fun c -> Option.bind c Query.Collation.of_bson) collations in
  for _ = 1 to 60_000 do same_key ?collation:(Random_bson.pick all) (Random_bson.value 1) done;
  check (Printf.sprintf "C has made %d of them" !made) (!made > 30_000)

let%test_unit "where a value ends, whichever way round it is" =
  Random.init 23;
  let value () = if Random.bool () then Random_bson.value 2 else fst (Random_numbers.pair ()) in
  for _ = 1 to 60_000 do
    let turned = Random.bool () in
    let some () = let e = Query.Key_codec.encode (value ()) in if turned then Query.Key_codec.complement e else e in
    let first = some () and second = some () in
    let is what expected got = if got <> expected then fail (Printf.sprintf "%s: %d and not %d in %s | %s" what got expected (hex first) (hex second)) in
    let both = first ^ second and n = String.length first in
    is "the first" n (behind both 0 turned);
    is "the second" (String.length both) (behind both n turned);
    (* one that is cut off has no end *)
    if n < 200 then for cut = 0 to n - 1 do is "a part" (-1) (behind (String.sub first 0 cut) 0 turned) done
  done

let%test_unit "anything at all has an end inside of it, or none" =
  Random.init 24;
  for _ = 1 to 300_000 do
    let s = String.init (Random.int 40) (fun _ -> Char.chr (if Random.bool () then Random.int 256 else Random.int 3 + 0xc0)) in
    let to_ = behind s 0 (Random.bool ()) in
    check (hex s) (to_ = -1 || (to_ > 0 && to_ <= String.length s))
  done
