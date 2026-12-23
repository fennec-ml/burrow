type tree = { here : int option; below : (string * tree) list }
type t = { counts : float array; language : Language.t; override : string; tree : tree }

(* Stands for every string. One that has no weight of its own counts 1, whatever the weight of this. *)
let every = "$**"

(* [paths] are what is left of the paths of the weights, with the places of these *)
let rec tree paths =
  let here = List.find_map (function [], place -> Some place | _ -> None) paths in
  let names = List.sort_uniq String.compare (List.filter_map (function name :: _, _ -> Some name | _ -> None) paths) in
  let under name = List.filter_map (function first :: rest, place when first = name -> Some (rest, place) | _ -> None) paths in
  { here; below = List.map (fun name -> (name, tree (under name))) names }

let make ~weights ~language ~override =
  let paths = List.mapi (fun place (path, _) -> (String.split_on_char '.' path, place)) weights in
  { counts = Array.of_list (List.map (fun (path, weight) -> if path = every then 1. else weight) weights); language; override; tree = tree paths }

let first_names t = if List.mem_assoc every t.tree.below then None else Some (t.override :: List.map fst t.tree.below)

let nothing = { here = None; below = [] }

let language_in t outer fields =
  match Bson.field t.override fields with
  | None -> outer
  | Some (String name) -> (
      match Language.of_name name with Some language -> language | None -> Query.Refused.refuse 17262 "language override unsupported: %s" name)
  | Some _ -> Query.Refused.refuse 17261 "found language override field in document with non-string type"

let iter t doc found =
  let everywhere = Option.bind (List.assoc_opt every t.tree.below) (fun tree -> tree.here) in
  let rec document language tree fields =
    let language = language_in t language fields in
    let field (name, v) =
      if everywhere = None || name <> t.override then
        match List.assoc_opt name tree.below with
        | Some tree -> value language tree v
        | None -> if everywhere <> None then value language nothing v
    in
    List.iter field fields
  and value language tree (v : Bson.t) =
    match v with
    | String text -> Option.iter (fun weight -> found text ~weight language) (if tree.here = None then everywhere else tree.here)
    | Document fields -> if tree.below <> [] || everywhere <> None then document language tree fields
    | Array l -> List.iter (element language tree) l
    | _ -> ()
  and element language tree (v : Bson.t) =
    match v with Array _ when everywhere = None -> () | v -> value language tree v
  in
  document t.language t.tree (Bson.fields doc)

let strings t doc =
  let all = ref [] in
  iter t doc (fun text ~weight language -> all := (text, weight, language.name) :: !all);
  !all

let size t doc =
  let sum = ref 0 in
  iter t doc (fun text ~weight:_ _ -> sum := !sum + String.length text);
  !sum

let same t a b = a == b || strings t a = strings t b
