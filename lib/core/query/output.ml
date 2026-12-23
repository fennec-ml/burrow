open Refused

type matched = Replace | Keep | Merge | Fail | Pipeline of (string * Expr.t * Bson.t ref) list * Modifier.t
type how = Out | Into of { on : string list; matched : matched; unmatched : [ `Insert | `Discard | `Fail ] }
type t = { db : string option; into : string; how : how }

let options name known (spec : Bson.t) =
  List.iter (fun (k, _) -> if not (List.mem k known) then refuse 40415 "BSON field '%s.%s' is an unknown field." name k) (Bson.fields spec);
  Bson.get spec

let place name (v : Bson.t) =
  match v with
  | String into when into <> "" -> (None, into)
  | Document _ -> (
    match options name [ "db"; "coll" ] v with
    | part -> ( match (part "db", part "coll") with Some (String db), Some (String into) -> (Some db, into) | _ -> refuse 16990 "%s needs 'db' and 'coll'" name))
  | _ -> refuse 16990 "%s only supports a string or object argument, but found %s" name (Schema.type_name v)

let merge (spec : Bson.t) =
  let name = "$merge" in
  let part = match spec with Document _ -> options name [ "into"; "on"; "let"; "whenMatched"; "whenNotMatched" ] spec | v -> fun k -> if k = "into" then Some v else None in
  let db, into = place name (match part "into" with Some v -> v | None -> refuse 40414 "BSON field '$merge.into' is missing but a required field") in
  let on =
    match part "on" with
    | None -> [ "_id" ]
    | Some (String s) -> [ s ]
    | Some (Array (_ :: _ as l)) -> List.map (function Bson.String s -> s | _ -> refuse 51134 "$merge 'on' array elements must be strings") l
    | Some (Array []) -> refuse 51187 "If explicitly specifying $merge 'on', must include at least one field"
    | Some v -> refuse 51186 "$merge 'on' field  must be either a string or an array of strings, but found %s" (Schema.type_name v)
  in
  let matched =
    match part "whenMatched" with
    | None -> Merge
    | Some (String "replace") -> Replace
    | Some (String "keepExisting") -> Keep
    | Some (String "merge") -> Merge
    | Some (String "fail") -> Fail
    | Some (Array stages) ->
      let incoming = [ ("new", Bson.String "$$ROOT") ] in
      let given = match part "let" with Some v -> List.filter (fun (k, _) -> k <> "new") (Bson.fields v) @ incoming | None -> incoming in
      let lets = List.map (fun (name, e) -> (name, Expr.compile e, ref Bson.Null)) given in
      Pipeline (lets, Modifier.compile ~vars:(List.map (fun (name, _, cell) -> (name, cell)) lets) (Array stages))
    | Some v -> refuse (match v with String _ -> 2 | _ -> 14) "%s is not a value for $merge.whenMatched" (Bson.to_string v)
  in
  (match (matched, part "let") with Pipeline _, _ | _, None -> () | _ -> refuse 51199 "Cannot use 'let' variables with 'whenMatched' mode that is not a pipeline");
  let unmatched =
    match part "whenNotMatched" with
    | None | Some (String "insert") -> `Insert
    | Some (String "discard") -> `Discard
    | Some (String "fail") -> `Fail
    | Some v -> refuse 2 "Enumeration value '%s' for field '$merge.whenNotMatched' is not a valid value." (Bson.to_string v)
  in
  { db; into; how = Into { on; matched; unmatched } }

let rec split = function
  | [] -> ([], None)
  | [ Bson.Document [ ("$out", v) ] ] -> let db, into = place "$out" v in ([], Some { db; into; how = Out })
  | [ Document [ ("$merge", v) ] ] -> ([], Some (merge v))
  | stage :: rest -> let rest, output = split rest in (stage :: rest, output)

type target = {
  indexes : Key.spec list;
  insert : Bson.t -> unit;
  update : Bson.t -> (Bson.t -> Bson.t) -> bool;
  clear : unit -> unit;
}

(* What tells which document of the target is meant. *)
let key on ~sparse doc =
  let value path =
    let rec at (v : Bson.t) names =
      match (v, names) with
      | Array _, _ -> refuse 51185 "$merge write error: 'on' field '%s' is an array" path
      | _, [] -> v
      | _, name :: rest -> at (Option.value ~default:Bson.Null (Bson.get v name)) rest
    in
    match at doc (String.split_on_char '.' path) with
    | Null when sparse -> refuse 51132 "$merge write error: 'on' field '%s' cannot be missing or null, as the index on it is sparse" path
    | v -> (path, v)
  in
  Bson.Document (List.map value on)

(* Each document becomes an update of the one that is there. If none is, it is inserted as it is. *)
let merge_into target ~on ~matched ~unmatched docs =
  let supports (i : Key.spec) =
    i.unique && i.partial = None && List.sort compare (List.map (fun (f : Key.field) -> f.name) i.fields) = List.sort compare on
  in
  let sparse =
    on <> [ "_id" ]
    && match List.find_opt supports target.indexes with Some i -> i.sparse | None -> refuse 51183 "Cannot find index to verify that join fields will be unique"
  in
  let nothing = Modifier.compile (Array []) in
  let change doc =
    match matched with
    | Fail | Keep -> nothing
    | Replace -> Modifier.replace doc
    | Merge -> Modifier.compile (Document [ ("$set", doc) ])
    | Pipeline (lets, change) ->
      let give (name, e, cell) = match Expr.run e doc with v when v == Expr.missing -> refuse 17276 "Use of undefined variable: %s" name | v -> cell := v in
      List.iter give lets;
      change
  in
  (* names that cannot be paths do no harm to a document that is inserted *)
  let change doc = if unmatched = `Insert then fun before -> Modifier.apply (change doc) before else Modifier.apply (change doc) in
  let one (key, doc) =
    let is_new = matched = Fail || (List.mem "_id" on && Bson.get doc "_id" = None) in
    let found = (not is_new) && target.update key (change doc) in
    if (not found) && unmatched = `Insert then target.insert doc;
    found
  in
  let found = List.map one (List.map (fun doc -> (key on ~sparse doc, doc)) docs) in
  if unmatched = `Fail && List.mem false found then
    refuse 13113 "$merge could not find a matching document in the target collection for at least one document in the source collection"

let write t target docs =
  match t.how with
  | Out -> target.clear (); List.iter target.insert docs
  | Into { on; matched; unmatched } -> merge_into target ~on ~matched ~unmatched docs
