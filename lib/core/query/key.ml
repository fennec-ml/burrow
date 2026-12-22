type field = { name : string; path : Path.t; down : bool }
type kind = Ordered | Places

type spec = {
  name : string;
  keys : Bson.t;
  kind : kind;
  fields : field list;
  unique : bool;
  sparse : bool;
  partial : (Bson.t * Matcher.t) option;
  expire_after : float option;
}

let field (name, (v : Bson.t)) =
  if name = "" || Bson.is_operator_key name then Refused.refuse 67 "bad index key: %S" name;
  let at down = ({ name; path = Path.parse name; down }, Ordered) in
  match v with
  | String "hashed" -> at false
  | String ("2dsphere" | "2d") -> (fst (at false), Places)
  | v -> (
    match Bson.as_float v with
    | Some d when d <> 0. && not (Float.is_nan d) -> at (d < 0.)
    | _ -> Refused.refuse 67 "Values in v:2 index key pattern cannot be %s" (Bson.to_string v))

let spec ?(unique = false) ?(sparse = false) ?partial ?expire_after ~name keys =
  let fields = match Bson.fields keys with [] -> Refused.refuse 67 "Index keys cannot be empty" | l -> List.map field l in
  if name = "" then Refused.refuse 67 "The index name cannot be empty";
  if sparse && partial <> None then Refused.refuse 67 "cannot mix \"partialFilterExpression\" and \"sparse\" options";
  (match (expire_after, fields) with
   | None, _ | Some _, [ _ ] -> ()
   | Some _, _ -> Refused.refuse 67 "TTL indexes are single-field indexes, compound indexes do not support TTL");
  { name;
    keys;
    kind = (if List.exists (fun (_, kind) -> kind = Places) fields then Places else Ordered);
    fields = List.map fst fields;
    unique;
    sparse;
    partial = Option.map (fun p -> (p, Matcher.compile p)) partial;
    expire_after }

let description t : (string * Bson.t) list =
  let given name = function None -> [] | Some v -> [ (name, v) ] in
  [ ("v", Bson.Int 2); ("key", t.keys); ("name", String t.name) ]
  @ (if t.unique then [ ("unique", Bson.Bool true) ] else [])
  @ (if t.sparse then [ ("sparse", Bson.Bool true) ] else [])
  @ given "partialFilterExpression" (Option.map fst t.partial)
  @ given "expireAfterSeconds" (Option.map (fun s : Bson.t -> if Float.is_integer s && s < 2e9 then Int (int_of_float s) else Float s) t.expire_after)

let truth d name = match Bson.get d name with Some (Bool b) -> b | Some v -> Bson.as_float v |> Option.fold ~none:false ~some:(fun f -> f <> 0.) | None -> false

let of_description d =
  let keys = Option.value ~default:Bson.Null (Bson.get d "key") in
  let default (name, v) = name ^ "_" ^ match (v : Bson.t) with String s -> s | v -> ( match Bson.as_float v with Some f -> Printf.sprintf "%g" f | None -> "") in
  let name = match Bson.get_string d "name" with Some n -> n | None -> String.concat "_" (List.map default (Bson.fields keys)) in
  spec ~name keys ~unique:(truth d "unique") ~sparse:(truth d "sparse")
    ?partial:(Bson.get d "partialFilterExpression")
    ?expire_after:(Option.bind (Bson.get d "expireAfterSeconds") Bson.as_float)

let known t all =
  let same a b = Bson.equal (Document (description a)) (Document (description b)) in
  (* two may have the same fields if they hold other documents or refuse others *)
  let alike (a : spec) (b : spec) =
    Bson.equal a.keys b.keys && a.unique = b.unique && a.sparse = b.sparse
    && Option.equal Bson.equal (Option.map fst a.partial) (Option.map fst b.partial)
  in
  match List.find_opt (fun (o : spec) -> o.name = t.name) all with
  | Some o when same o t -> true
  | Some o when alike o t -> Refused.refuse 85 "An equivalent index already exists with the same name but different options: %s" t.name
  | Some _ -> Refused.refuse 86 "An existing index has the same name as the requested index: %s" t.name
  | None -> ( match List.find_opt (alike t) all with Some o -> Refused.refuse 85 "Index already exists with a different name: %s" o.name | None -> false)

(* Where a field of the key stands: at its value, or before an array to open. [depth] is how much of the path led there. *)
type place = Value of Bson.t | Opens of { elements : Bson.t list; rest : Path.t option; whole : Path.t; depth : int }

let rec go whole depth (path : Path.t option) (v : Bson.t) =
  match (path, v) with
  | None, Array elements -> Opens { elements; rest = None; whole; depth }
  | None, v -> Value v
  | Some p, Document d -> ( match Bson.field p.name d with Some v -> go whole (depth + 1) p.rest v | None -> Value Null)
  | Some p, Array l -> (
    match if p.index < 0 then None else List.nth_opt l p.index with
    | Some v when not (List.exists (fun e -> Option.is_some (Bson.get e p.name)) l) -> go whole (depth + 1) p.rest v
    | _ -> Opens { elements = l; rest = path; whole; depth })
  | Some _, _ -> Value Null

let find path doc = go path 0 (Some path) doc

let rec same_way n (a : Path.t) (b : Path.t) =
  n = 0 || (a.name = b.name && match (a.rest, b.rest) with Some a, Some b -> same_way (n - 1) a b | _ -> n = 1)

(* An array has an entry for each element, and all the fields inside of it stand at the same one. Two arrays would need one
   for each pair. *)
let rec expand places =
  match List.find_map (function Opens o -> Some (o.elements, o.whole, o.depth) | Value _ -> None) places with
  | None -> [ List.map (function Value v -> v | Opens _ -> assert false) places ]
  | Some (elements, whole, depth) ->
    let another = function Opens o -> o.depth <> depth || not (same_way depth o.whole whole) | Value _ -> false in
    if List.exists another places then Refused.refuse 171 "cannot index parallel arrays";
    let at e = function
      | Value _ as p -> p
      | Opens { rest = None; _ } -> Value (Option.value ~default:Path.empty e)
      | Opens o -> ( match e with Some (Bson.Document _ as e) -> go o.whole o.depth o.rest e | _ -> Value Null)
    in
    if elements = [] then expand (List.map (at None) places) else List.concat_map (fun e -> expand (List.map (at (Some e)) places)) elements

let absent fields doc =
  List.for_all
    (fun { path; _ } ->
      let none = ref true in
      Path.keys path doc (fun v -> if Option.is_some v then none := false);
      !none)
    fields

let of_document (spec : spec) doc =
  if spec.kind = Places || (spec.sparse && absent spec.fields doc) || (match spec.partial with Some (_, m) -> not (Matcher.matches m doc) | None -> false) then []
  else
    match List.map (fun { path; _ } -> find path doc) spec.fields with
    | places when List.for_all (function Value _ -> true | Opens _ -> false) places -> expand places
    | places -> List.sort_uniq (List.compare Bson.compare) (expand places)

let opens (spec : spec) doc = List.exists (fun { path; _ } -> match find path doc with Opens _ -> true | Value _ -> false) spec.fields
