(* The ways of a path through documents and arrays. *)
open Burrow_core
open Query
open Hunt_unit

(* What Path.exists has to say, one way after the other. *)
let rec exists (path : Path.t) ~open_last ~missing test (v : Bson.t) =
  match v with
  | Document fields -> (
    match (Bson.field path.name fields, path.rest) with
    | None, _ -> missing
    | Some v, Some rest -> exists rest ~open_last ~missing test v
    | Some (Array l as v), None when open_last -> List.exists test l || test v
    | Some v, None -> test v)
  | Array elements ->
    let element i (e : Bson.t) =
      (match e with Document _ -> exists path ~open_last ~missing test e | _ -> false)
      || i = path.index
         && match (path.rest, e) with
            | None, _ -> test e
            | Some rest, (Document _ | Array _) -> exists rest ~open_last ~missing test e
            | Some _, _ -> false
    in
    List.exists Fun.id (List.mapi element elements)
  | _ -> missing

let%test_unit "ways that fork lead where each of them would" =
  Random.init 5;
  let name () = string_of_int (Random.int 2) in
  let rec value depth : Bson.t =
    match if depth = 0 then 0 else Random.int 5 with
    | 0 -> Int (Random.int 3)
    | 1 | 2 -> Document (List.sort_uniq (fun (a, _) (b, _) -> compare a b) (List.init (1 + Random.int 2) (fun _ -> (name (), value (depth - 1)))))
    | _ -> Array (List.init (Random.int 3) (fun _ -> value (depth - 1)))
  in
  let found = ref 0 in
  for _ = 1 to 100_000 do
    let v = value 6 and text = String.concat "." (List.init (1 + Random.int 5) (fun _ -> name ())) in
    let open_last = Random.bool () and missing = Random.int 4 = 0 and path = Path.parse text in
    let test v = v = Bson.Int 0 in
    let expected = exists path ~open_last ~missing test v in
    if expected then incr found;
    if Path.exists path ~open_last ~missing test v <> expected then fail (Printf.sprintf "%s in %s: %b" text (Bson.to_string v) expected)
  done;
  check (Printf.sprintf "both answers are frequent: %d" !found) (!found > 10_000 && !found < 90_000)

(* {0: [{0: [...]}]}: at each array the path goes on with its number and with its name *)
let forking n = List.fold_left (fun v _ -> Bson.doc [ ("0", Bson.array [ v ]) ]) (Bson.int 1) (List.init n Fun.id)
let zeros n = String.concat "." (List.init n (fun _ -> "0"))

let%test_unit "more ways than anyone can try [budget 1s: one after the other they take longer than the universe is old]" =
  let doc = Bson.doc [ ("a", Bson.array [ forking 80 ]) ] in
  let selects n v = Matcher.matches (Matcher.compile (Bson.doc [ ("a." ^ zeros n, Bson.int v) ])) doc in
  check "by the names alone, by all numbers, and by some of them" (selects 80 1 && selects 161 1 && selects 120 1);
  check "not found" (not (selects 79 1 || selects 162 1 || selects 120 2));
  let c = Minimongo.create () in
  ignore (Minimongo.insert c doc);
  let selector = Bson.doc [ ("a." ^ zeros 100, Bson.int 1) ] in
  ignore (Minimongo.modify c (Backend.query ~selector ()) (Bson.doc [ ("$set", Bson.doc [ ("a.$.b", Bson.int 5) ]) ]));
  check "and which element it was" (Minimongo.count (Minimongo.find c ~selector:(Bson.doc [ ("a.b", Bson.int 5) ]) ()) = 1)

let () = exit (run ())
