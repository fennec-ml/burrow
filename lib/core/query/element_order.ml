open Refused

(* the names that lead to a value, none if it is the element itself, and 1 or -1 *)
type t = { fields : (string list * int) list; collation : Collation.t option }

let compile ?collation (order : Bson.t) =
  let sign v = match Num.to_int64 v with Some 1L -> Some 1 | Some -1L -> Some (-1) | _ -> None in
  let wrong code = refuse code "an order is 1 or -1, for the elements or for each of some fields, not %s" (Bson.to_string order) in
  let field (path, v) =
    let names = String.split_on_char '.' path in
    if List.mem "" names then refuse 2942505 "'%s' is no path to sort by" path;
    match sign v with Some sign -> (names, sign) | None -> wrong 2942505
  in
  let fields =
    match (order, sign order) with
    | Document [], _ -> wrong 2942505
    | Document fields, _ -> List.map field fields
    | _, Some sign -> [ ([], sign) ]
    | _ -> wrong (if Num.is_number order then 2942506 else 2942507)
  in
  { fields; collation }

let reverse t = { t with fields = List.map (fun (names, sign) -> (names, -sign)) t.fields }

let rec at names (v : Bson.t) =
  match (names, v) with
  | [], _ -> v
  | name :: rest, Document d -> ( match Bson.field name d with Some v -> at rest v | None -> Null)
  | name :: rest, Array l -> (
    match int_of_string_opt name with
    | Some i when i >= 0 && string_of_int i = name -> ( match List.nth_opt l i with Some v -> at rest v | None -> Null)
    | _ -> Null)
  | _ -> Null

let key t (v : Bson.t) =
  Pace.step ();
  let one i (names, _) =
    Pace.at i;
    match (names, v) with [], _ | _, Document _ -> Collation.value t.collation (at names v) | _ -> Bson.Null
  in
  List.mapi one t.fields

let compare_keys fields a b =
  let rec from i fields a b =
    match (fields, a, b) with
    | (_, sign) :: fields, x :: a, y :: b -> Pace.at i; ( match Bson.compare x y with 0 -> from (i + 1) fields a b | c -> sign * c)
    | _ -> 0
  in
  from 0 fields a b

let sort t l =
  match t with
  | { fields = [ ([], sign) ]; collation = None } -> Pace.sort (fun a b -> sign * Bson.compare a b) l
  | _ -> List.map (fun v -> (key t v, v)) l |> Pace.sort (fun (a, _) (b, _) -> compare_keys t.fields a b) |> List.map snd
