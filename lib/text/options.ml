open Query

type t = { keys : Bson.t; ordinary : (string * Bson.t) list; before : int; options : (string * Bson.t) list; fields : Fields.t }

let refuse format = Refused.refuse 67 format
let wrong_type name expected v = Refused.refuse 14 "The field '%s' must be %s, but got %s" name expected (Schema.type_name v)

(* ---- keys -------------------------------------------------------------------------------------------- *)

let is_text (name, v) = v = Bson.String "text" || name = "_ftsx"
let is_every name = name = "$**"
let has_dollar part = String.starts_with ~prefix:"$" part

let check_name name =
  let parts = String.split_on_char '.' name in
  if name = "" then refuse "Index keys cannot be an empty field.";
  if List.mem "" parts then refuse "Index keys cannot contain an empty field.";
  if List.exists has_dollar parts && not (is_every name) then refuse "Index key contains an illegal field name: field name starts with '$'."

(* the names of the texts, unless they are where an index that is listed has them, among the weights *)
let texts keys =
  match List.map fst (List.filter is_text keys) with
  | [ "_fts"; "_ftsx" ] -> None
  | "_fts" :: "_ftsx" :: _ -> refuse "'text' fields in index must all be adjacent"
  | "_fts" :: _ -> refuse "expected _ftsx after _fts"
  | names when List.mem "_ftsx" names || List.mem "_fts" names -> refuse "text index with reserved fields _fts/_ftsx not allowed"
  | names -> List.iter check_name names; Some names

let rec behind = function key :: rest when is_text key -> behind rest | rest -> rest

(* those before the texts, and those behind *)
let ordinary keys =
  let before = List.of_seq (Seq.take_while (fun key -> not (is_text key)) (List.to_seq keys)) in
  let after = behind (List.filteri (fun at _ -> at >= List.length before) keys) in
  if List.exists is_text after then refuse "'text' fields in index must all be adjacent";
  (before, after)

(* ---- options ------------------------------------------------------------------------------------------ *)

let weight (name, v) =
  let parts = String.split_on_char '.' name in
  if name = "" then refuse "weight cannot be on an empty field";
  if List.mem "" parts then refuse "weight cannot have empty path component";
  if List.exists has_dollar parts && not (is_every name) then refuse "weight cannot have path component with $ prefix";
  match Bson.as_float v with
  | None -> refuse "weight for text index needs numeric type"
  | Some f ->
    let f = Float.trunc f in
    if not (f > 0. && f < 100_000.) then refuse "text index weight must be in the exclusive interval (0,100000) but found: %.0f" f;
    (name, int_of_float f)

let given_weights (v : Bson.t option) =
  match v with
  | None -> []
  | Some (Document fields) -> List.map weight fields
  | Some (String name) when is_every name -> [ (name, 1) ]
  | Some (String _) -> refuse "text index option 'weights' must be an object"
  | Some v -> wrong_type "weights" "an object" v

let weights names given =
  let given = given_weights given in
  if names = None && given = [] then refuse "text index option 'weights' must specify fields or the wildcard";
  let others = List.filter (fun name -> not (List.mem_assoc name given)) (List.sort_uniq String.compare (Option.value ~default:[] names)) in
  List.sort (fun (a, _) (b, _) -> String.compare a b) (given @ List.map (fun name -> (name, 1)) others)

let text name ~default (v : Bson.t option) = match v with None -> default | Some (String text) -> text | Some v -> wrong_type name "a string" v

(* An index of an older version comes from an old database, and is made as one of version 3: that finds the same words, and those with other accents, too. *)
let check_version (v : Bson.t option) =
  match (v, Option.bind v Bson.as_float) with
  | None, _ -> ()
  | Some v, None -> wrong_type "textIndexVersion" "a number" v
  | Some _, Some f -> if not (f >= 1. && f < 4.) then refuse "bad textIndexVersion: %.0f" (Float.trunc f)

let read keys ~options =
  let given name = List.assoc_opt name options in
  let names = texts keys in
  let before, after = ordinary keys in
  let weights = weights names (given "weights") in
  let default = text "default_language" ~default:"english" (given "default_language") in
  let language = match Language.of_name default with Some language -> language | None -> refuse "default_language is not valid" in
  let override = text "language_override" ~default:"language" (given "language_override") in
  if override = "" || String.contains override '.' || has_dollar override then refuse "language_override is not valid";
  check_version (given "textIndexVersion");
  { keys = Document (before @ [ ("_fts", Bson.String "text"); ("_ftsx", Int 1) ] @ after);
    ordinary = before @ after;
    before = List.length before;
    options =
      [ ("weights", Document (List.map (fun (name, weight) -> (name, Bson.Int weight)) weights));
        ("default_language", String default);
        ("language_override", String override);
        ("textIndexVersion", Int 3) ];
    fields = Fields.make ~weights:(List.map (fun (name, weight) -> (name, float_of_int weight)) weights) ~language ~override }
