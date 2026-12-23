type t = Bson.t
type change = Gone | Is of Bson.t | New of Bson.t | Within of t

let fields l : t =
  let part name pick =
    match List.filter_map (fun (field, change) -> Option.map (fun v -> (field, v)) (pick change)) l with [] -> [] | fields -> [ (name, Bson.Document fields) ]
  in
  Document
    (part "d" (function Gone -> Some (Bson.Bool false) | _ -> None)
    @ part "u" (function Is v -> Some v | _ -> None)
    @ part "i" (function New v -> Some v | _ -> None)
    @ List.filter_map (function name, Within t -> Some ("s" ^ name, t) | _ -> None) l)

let elements ?length l : t =
  let element (i, change) =
    match change with Within t -> (Printf.sprintf "s%d" i, t) | Is v | New v -> (Printf.sprintf "u%d" i, v) | Gone -> (Printf.sprintf "u%d" i, Bson.Null)
  in
  Document ((("a", Bson.Bool true) :: Option.to_list (Option.map (fun n -> ("l", Bson.Int n)) length)) @ List.map element l)

(* ---- between two documents --------------------------------------------------------------------- *)

(* the bytes of a value, without those of the document around it *)
let size v = String.length (Codec.encode (Document [ ("", v) ])) - 7

(* What changed inside is told if that is shorter than the new value. *)
let rec value (before : Bson.t) (after : Bson.t) =
  let within = match (before, after) with Document a, Document b -> Some (documents a b) | Array a, Array b -> Some (arrays a b) | _ -> None in
  match within with Some t when size t < size after -> Within t | _ -> Is after

(* The fields that both have in the same order stay. Another one is gone, and new again if it is behind them now. *)
and documents before after =
  let rec walk gone changed before after =
    match (before, after) with
    | (name, _) :: before, (other, _) :: _ when not (String.equal name other) -> walk (name :: gone) changed before after
    | (name, v) :: before, (_, w) :: after -> walk gone (if Bson.same v w then changed else (name, value v w) :: changed) before after
    | _ ->
      let gone = List.filter (fun name -> not (List.mem_assoc name after)) (List.rev_append gone (List.map fst before)) in
      fields (List.map (fun name -> (name, Gone)) gone @ List.rev_append changed (List.map (fun (name, v) -> (name, New v)) after))
  in
  walk [] [] before after

and arrays before after =
  let rec walk i changed before after =
    match (before, after) with
    | v :: before, w :: after -> walk (i + 1) (if Bson.same v w then changed else (i, value v w) :: changed) before after
    | _ -> elements ?length:(if before = [] then None else Some i) (List.rev_append changed (List.mapi (fun j v -> (i + j, New v)) after))
  in
  walk 0 [] before after

(* A document of the log with changes in it has 15 bytes more than one with a document. *)
let between ~before ~after =
  let t = documents (Bson.fields before) (Bson.fields after) in
  if size t + 15 < size after then Some t else None

(* ---- done again ----------------------------------------------------------------------------------- *)

let rest name = String.sub name 1 (String.length name - 1)

let rec apply t (before : Bson.t) : Bson.t =
  match (Bson.fields t, before) with
  | ("a", Bool true) :: changes, Array elements -> Array (List.fold_left in_elements elements changes)
  | sections, Document fields -> Document (List.fold_left in_fields fields sections)
  | _ -> invalid_arg "Delta.apply: this is not the document that was changed"

and in_fields fields (section, changes) =
  let without names = List.filter (fun (name, _) -> not (List.mem_assoc name names)) fields in
  match (section, Bson.fields changes) with
  | "d", gone -> without gone
  | "u", changed -> List.map (fun (name, v) -> (name, Option.value ~default:v (Bson.field name changed))) fields
  | "i", added -> without added @ added
  | _ -> List.map (fun (name, v) -> (name, if String.equal name (rest section) then apply changes v else v)) fields

and in_elements elements (name, v) =
  match (name, v) with
  | "l", Bson.Int n -> List.filteri (fun i _ -> i < n) elements
  | _ ->
    let place = int_of_string (rest name) and n = List.length elements in
    let change old = if name.[0] = 's' then apply v old else v in
    if place < n then List.mapi (fun i old -> if i = place then change old else old) elements
    else elements @ List.init (place - n) (fun _ -> Bson.Null) @ [ v ]

(* ---- for change streams -------------------------------------------------------------------------- *)

type step = Name of string | Index of int

let show path = String.concat "." (List.map (function Name s -> s | Index i -> string_of_int i) path)

(* A name that could be the number of an element, or two names. *)
let is_ambiguous path =
  let number s = s <> "" && (s = "0" || s.[0] <> '0') && String.for_all (fun c -> c >= '0' && c <= '9') s in
  let step i = function Name s -> String.contains s '.' || (i > 0 && number s) | Index _ -> false in
  List.exists Fun.id (List.mapi step path)

let describe ?(expanded = false) t =
  let updated = ref [] and removed = ref [] and truncated = ref [] and ambiguous = ref [] in
  let say list path v =
    let path = List.rev path in
    if is_ambiguous path && not (List.mem path !ambiguous) then ambiguous := path :: !ambiguous;
    list := (show path, v) :: !list
  in
  let rec go path t =
    let each list l = List.iter (fun (name, v) -> say list (Name name :: path) v) (Bson.fields l) in
    let field = function "d", l -> each removed l | ("u" | "i"), l -> each updated l | name, t -> go (Name (rest name) :: path) t in
    let element = function
      | "l", n -> say truncated path n
      | name, v ->
        let path = Index (int_of_string (rest name)) :: path in
        if name.[0] = 's' then go path v else say updated path v
    in
    match Bson.fields t with ("a", Bool true) :: l -> List.iter element l | l -> List.iter field l
  in
  go [] t;
  let step = function Name s -> Bson.String s | Index i -> Int i in
  Bson.Document
    ([ ("updatedFields", Bson.Document (List.rev !updated)); ("removedFields", Array (List.rev_map (fun (path, _) -> Bson.String path) !removed));
       ("truncatedArrays", Array (List.rev_map (fun (path, n) -> Bson.Document [ ("field", String path); ("newSize", n) ]) !truncated)) ]
    @ if expanded then [ ("disambiguatedPaths", Bson.Document (List.rev_map (fun path -> (show path, Bson.Array (List.map step path))) !ambiguous)) ] else [])
