open Refused

(* lib/raw/{sort,ordered}.c read these *)
type field = { name : string; path : Path.t; dir : int }
type t = { fields : field list; paths : Path.t list; backwards : bool; natural : bool; whole : bool; collation : Collation.t option }

let direction name (v : Bson.t) =
  match v with
  | Document [ ("$meta", String (("textScore" | "score" | "geoNearDistance" | "searchScore" | "vectorSearchScore") as name)) ] -> Scored.refuse name
  | Document [ ("$meta", kind) ] -> refuse 31138 "Illegal $meta sort: $meta: %s" (Bson.to_string kind)
  | Document (_ :: _ :: _ as l) when List.mem_assoc "$meta" l -> refuse 9 "Cannot have additional keys in a $meta sort specification"
  | Document _ -> refuse 17312 "$meta is the only expression supported by $sort"
  | _ -> (
    match Num.to_long v with
    | Some 1L -> 1
    | Some -1L -> -1
    | None when not (Num.is_number v) -> refuse 15974 "Illegal key in $sort specification: %s: %s" name (Bson.to_string v)
    | _ -> refuse 15975 "$sort key ordering must be 1 (for ascending) or -1 (for descending)")

(* In a collection an _id is no array. Where a stage makes one of it, an order by nothing else does not look into it. *)
let make ?(alone = true) ?(natural = false) ?(backwards = false) ?collation fields =
  let whole = alone && match fields with [ { name; _ } ] -> name = "_id" | _ -> false in
  { fields; paths = List.map (fun f -> f.path) fields; backwards; natural; whole; collation }

let none = make []

let best_first name = { name = Scored.field; path = Path.of_names [ Scored.field; name ]; dir = -1 }

let compile ?alone ?(vars = Vars.none) (spec : Bson.t) =
  let field fields (name, (v : Bson.t)) =
    if List.exists (fun f -> f.name = name) fields then refuse 7472500 "$sort key must not contain duplicate keys: '%s'" name;
    match Scored.by vars.meta v with
    | Some name -> best_first name :: fields
    | None ->
      let dir = direction name v in
      ignore (Path.names name);
      { name; path = Path.parse name; dir } :: fields
  in
  match spec with
  | Document [] when Option.is_none vars.collation -> none
  | Document fields when List.compare_length_with fields 32 > 0 -> refuse 13103 "too many compound keys"
  | Document fields -> make ?alone ?collation:vars.collation (List.rev (List.fold_left field [] fields))
  | _ -> refuse 15973 "the $sort key specification must be an object"

let of_top ?vars spec =
  let t = compile ?vars spec in
  make ~alone:false ?collation:t.collation (List.map (fun f -> { f with path = Path.unnumbered f.path }) t.fields)

let of_find ?vars (spec : Bson.t) =
  match spec with
  | Document [ ("$natural", v) ] when Bson.as_float v = Some 1. -> make ~natural:true []
  | Document [ ("$natural", v) ] when Bson.as_float v = Some (-1.) -> make ~natural:true ~backwards:true []
  | Document l when List.mem_assoc "$natural" l -> refuse 2 "$natural sort is 1 or -1, and has nothing beside it"
  | Document _ -> compile ?vars spec
  | _ -> refuse 14 "Expected field sort to be of type object"

let fields t = List.map (fun f -> (f.name, f.dir)) t.fields

let before name t =
  match List.rev t.fields with
  | last :: front when String.equal last.name name -> Some (make ?collation:t.collation (List.rev front), last.dir)
  | _ -> None

let paths t = t.paths
let takes_all t = match t.paths with [] -> true | [ path ] -> not (Path.has_number path) | _ -> false
let backwards t = t.backwards
let natural t = t.natural
let collation t = t.collation

(* nothing else sorts before null but MinKey *)
let compare_values (a : Bson.t) (b : Bson.t) =
  if a == Path.empty then if b == Path.empty then 0 else if b = Min_key then 1 else -1
  else if b == Path.empty then if a = Min_key then -1 else 1
  else Bson.compare a b

let compare_keys t a b =
  let rec go fields a b =
    match (fields, a, b) with
    | f :: fields, x :: a, y :: b -> ( match compare_values x y with 0 -> go fields a b | c -> f.dir * c)
    | _ -> 0
  in
  go t.fields a b

(* that of an empty array is behind the one of MinKey, and before all others *)
let prefix t key =
  match (t.fields, key) with
  | f :: _, v :: _ -> f.dir * if v == Path.empty then 1 else Bson.prefix v
  | _ -> 0

let parallel _ _ = Refused.refuse 2 "cannot sort with keys that are parallel arrays"

let seen t key = if Option.is_none t.collation then key else List.map (Collation.sorted t.collation) key

(* as the document has them, and as they are compared *)
let values_and_key t doc =
  let both values = (values, seen t values) in
  if t.whole then both [ Option.value ~default:Bson.Null (Bson.get doc "_id") ]
  else
    match Path.tuples ~parallel t.paths doc with
    | [ values ] -> both values
    | first :: others ->
      let least best values = let own = both values in if compare_keys t (snd own) (snd best) < 0 then own else best in
      List.fold_left least (both first) others
    | [] -> ([], [])

let key t doc = snd (values_and_key t doc)

let parts t =
  let part n f = (Expr.unless_array (Expr.compile (String ("$" ^ f.name))) (fun doc -> List.nth (fst (values_and_key t doc)) n), f.dir) in
  let is_field f = Path.top f.name <> Scored.field in
  if List.for_all is_field t.fields then Some (List.mapi part t.fields) else None

let keys t doc = List.map2 (fun v f -> (v, f.dir < 0)) (key t doc) t.fields
let compare t a b = compare_keys t (key t a) (key t b)

let sort_by ?(limit = max_int) t doc xs =
  if t.fields = [] || limit = 0 then List.of_seq (Seq.take limit xs)
  else begin
    let best = Best.make ~prefix:(fun (key, _) -> prefix t key) limit (fun (a, _) (b, _) -> compare_keys t a b) in
    Seq.iter (fun x -> Best.add best (key t (doc x), x)) xs;
    List.map snd (Best.list best)
  end

let sort ?limit t docs = if t.fields = [] && limit = None then docs else sort_by ?limit t Fun.id (List.to_seq docs)
