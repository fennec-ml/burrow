type kind = Ordered | Hashed | Sphere | Plane | Wildcard | Text | Columns

let refuse format = Refused.refuse 67 format

let fields : Bson.t -> (string * Bson.t) list = function
  | Document fields -> fields
  | v -> Refused.refuse 14 "The field 'key' must be an object, but got %s" (Schema.type_name v)

let kinds = [ ("hashed", Hashed); ("2dsphere", Sphere); ("2d", Plane); ("text", Text); ("wildcard", Wildcard); ("columnstore", Columns) ]
let is_wildcard (name, _) = snd (Wildcard.split name)
let is_text : Bson.t -> bool = function String _ -> true | _ -> false

(* The name of what makes it another index than an ordinary one, which stands in the place of a direction. *)
let plugin given =
  if List.exists (fun ((_, v) as field) -> is_wildcard field && not (is_text v)) given then Some "wildcard"
  else List.fold_left (fun last (_, v) -> match (v : Bson.t) with String s -> Some s | _ -> last) None given

let check_plugin = function
  | None | Some "" -> ()
  | Some "geoHaystack" -> refuse "GeoHaystack indexes cannot be created in version 5.0 and above"
  | Some "queryable_encrypted_range" -> refuse "EncryptedRange indexes cannot be created"
  | Some name -> if not (List.mem_assoc name kinds) then refuse "Unknown index plugin '%s'" name

(* the field below which the wildcard stands is in it already, and so is what is under that *)
let check_wildcard given =
  match List.filter is_wildcard given with
  | [] -> Refused.refuse 7246202 "No wildcard index field is specified for the wildcard index"
  | _ :: _ :: _ -> Refused.refuse 7246201 "Index Key can contain only one wildcard index field"
  | [ (wildcard, _) ] ->
    let above = String.concat "." (fst (Wildcard.split wildcard)) in
    let is_in (name, _) = name = above || (above <> "" && name <> wildcard && String.starts_with ~prefix:(above ^ ".") name) in
    let refuse (name, _) =
      Refused.refuse 7246204
        "A wildcard index field should not overlap with and index key fields if wildcard projection is empty, however '%s' is \
         overlapping with the wildcard index field."
        name
    in
    Option.iter refuse (List.find_opt is_in given)

let check_value plugin (v : Bson.t) =
  match (v, Bson.as_float v) with
  | String s, _ when Some s <> plugin -> refuse "Can't use more than one index plugin for a single index."
  | String "wildcard", _ -> refuse "The key pattern value for an 'wildcard' index must be a non-zero number, not a string."
  | String _, _ -> ()
  | _, Some f -> if f = 0. || Float.is_nan f then refuse "Values in the index key pattern cannot be %s." (if f = 0. then "0" else "NaN")
  | _, None ->
    refuse "Values in v:2 index key pattern cannot be of type %s. Only numbers > 0, numbers < 0, and strings are allowed." (Schema.type_name v)

let check_name (name, (v : Bson.t)) =
  let parts = String.split_on_char '.' name in
  let last = List.length parts - 1 in
  let check i part =
    if part = "" then refuse "Index keys cannot contain an empty field.";
    let is_wildcard = part = "$**" && if is_text v then name = part && (v = String "text" || v = String "columnstore") else i = last in
    if Bson.is_operator_key part && not (is_wildcard || (i > 0 && Path.is_reference part)) then
      refuse "Index key contains an illegal field name: field name starts with '$'."
  in
  Path.check_length name;
  if name = "" then refuse "Index keys cannot be an empty field.";
  if name = "_fts" && v <> String "text" then refuse "Index key contains an illegal field name: '_fts'";
  List.iteri check parts

(* the most bytes of all of them *)
let longest = 2048

let check ~projected given =
  if Codec.length (Document given) > longest then refuse "Index key pattern too large.";
  if given = [] then refuse "Index keys cannot be empty.";
  let plugin = plugin given in
  check_plugin plugin;
  if plugin = Some "wildcard" then check_wildcard given;
  List.iter (fun ((_, v) as field) -> check_value plugin v; check_name field) given;
  if plugin = Some "" then refuse "Values in the index key pattern cannot be empty strings";
  if (not projected) && List.compare_length_with given 1 > 0 && List.exists (fun (name, v) -> name = "$**" && not (is_text v)) given then
    refuse "Compound wildcard indexes on all fields must also specify 'wildcardProjection' option"

let kind ((_, v) as field) = match (v : Bson.t) with String name -> List.assoc name kinds | _ -> if is_wildcard field then Wildcard else Ordered
