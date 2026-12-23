open Refused
open Options

type matched = Replace | Keep | Merge | Fail | Pipeline of { lets : lets; change : Expr.vars -> Modifier.t; usual : Modifier.t Lazy.t }
type how = Out | Into of { on : string list; matched : matched; unmatched : [ `Insert | `Discard | `Fail ] }
type t = { db : string option; into : string; series : Bson.t option; how : how }

let check_name stage into ~reserved ~special =
  check_collection stage into;
  if String.contains into '$' then refuse reserved "%s cannot write to the collection '%s'" stage into;
  if String.starts_with ~prefix:"system." into then refuse special "%s cannot write to the special collection '%s'" stage into

let series o =
  let series = document o "timeseries" in
  let known = [ "timeField"; "metaField"; "granularity"; "bucketMaxSpanSeconds"; "bucketRoundingSeconds" ] in
  let check how =
    let o = read "$out.timeseries" known how in
    ignore (need string o "timeField", string o "metaField", string o "granularity", number o "bucketMaxSpanSeconds", number o "bucketRoundingSeconds")
  in
  Option.iter check series;
  series

let out (spec : Bson.t) =
  let name = "$out" in
  match spec with
  | String into -> { db = None; into; series = None; how = Out }
  | Document _ ->
    let o = read name [ "coll"; "db"; "timeseries" ] spec in
    let into = need string o "coll" in
    let db = need string o "db" in
    if db = "" then refuse 73 "%s: the name of a database must not be empty" name;
    { db = Some db; into; series = series o; how = Out }
  | _ -> refuse 16990 "%s only supports a string or object argument, but found %s" name (Schema.type_name spec)

let place name (v : Bson.t) =
  match v with
  | String "" -> refuse 5786800 "%s 'into' must not be an empty string" name
  | String into -> (None, into)
  | Document _ -> (
    let o = read (name ^ ".into") [ "db"; "coll" ] v in
    let db = string o "db" in
    match string o "coll" with None | Some "" -> refuse 5786801 "%s 'into' must name a collection" name | Some into -> (db, into))
  | _ -> refuse 51178 "%s 'into' must be either a string or an object, but found %s" name (Schema.type_name v)

let fields_of (v : Bson.t) =
  let field = function Bson.String path -> String.concat "." (Path.names path) | _ -> refuse 51134 "$merge 'on' array elements must be strings" in
  match v with
  | String _ -> [ field v ]
  | Array [] -> refuse 51187 "If explicitly specifying $merge 'on', must include at least one field"
  | Array l ->
    let on = List.map field l in
    if List.compare_lengths (List.sort_uniq String.compare on) on <> 0 then refuse 31465 "Found a duplicate field in $merge 'on'";
    on
  | _ -> refuse 51186 "$merge 'on' field must be either a string or an array of strings, but found %s" (Schema.type_name v)

let merge ?vars (spec : Bson.t) =
  let name = "$merge" in
  let o =
    match spec with
    | String into -> check_collection name into; read name [ "into" ] (Document [ ("into", spec) ])
    | _ -> read name [ "into"; "on"; "let"; "whenMatched"; "whenNotMatched" ] spec
  in
  let db, into = place name (need any o "into") in
  let on = Option.fold ~none:[ "_id" ] ~some:fields_of (any o "on") in
  let given = document o "let" in
  let matched =
    match any o "whenMatched" with
    | None | Some (String "merge") -> Merge
    | Some (String "replace") -> Replace
    | Some (String "keepExisting") -> Keep
    | Some (String "fail") -> Fail
    | Some (String other) -> refuse 2 "Enumeration value '%s' for field '$merge.whenMatched' is not a valid value." other
    | Some (Array l as stages) ->
      let own = Bson.String "$$ROOT" and given = Option.fold ~none:[] ~some:Bson.fields given in
      if List.exists (fun (variable, e) -> variable = "new" && e <> own) given then refuse 51273 "'let' may not define a value for the reserved 'new' variable other than '$$ROOT'";
      let lets = lets ?vars (Document (("new", own) :: List.remove_assoc "new" given)) in
      List.iter (fun stage -> ignore (Stage.of_spec stage)) l;
      let change vars = Modifier.compile ~vars stages in
      (* what else is wrong with it is not found before there is something to write *)
      Pipeline { lets; change; usual = lazy (change lets.vars) }
    | Some v -> refuse 51191 "$merge 'whenMatched' must be either a string or an array, but found %s" (Schema.type_name v)
  in
  (match matched with
   | Pipeline _ -> ()
   | _ -> if given <> None then refuse 51199 "Cannot use 'let' variables with a 'whenMatched' mode that is no pipeline");
  let unmatched =
    match string o "whenNotMatched" with
    | None | Some "insert" -> `Insert
    | Some "discard" -> `Discard
    | Some "fail" -> `Fail
    | Some other -> refuse 2 "Enumeration value '%s' for field '$merge.whenNotMatched' is not a valid value." other
  in
  (match (matched, unmatched) with
   | (Fail | Keep), (`Fail | `Discard) -> refuse 51181 "Combination of $merge modes 'whenMatched' and 'whenNotMatched' is not supported"
   | _ -> ());
  { db; into; series = None; how = Into { on; matched; unmatched } }

let read ?vars name spec =
  let is_out = name = "$out" in
  let t = if is_out then out spec else merge ?vars spec in
  if is_out then check_name name t.into ~reserved:20 ~special:17385 else check_name name t.into ~reserved:73 ~special:31319;
  t

let replaces t = match t.how with Out -> true | Into _ -> false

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
    | Pipeline { lets; change; usual } -> (
      lets.bind doc;
      (* a variable without a value is none *)
      match List.partition (fun (_, value) -> !value == Expr.missing) lets.vars with
      | [], _ -> Lazy.force usual
      | _, defined -> change defined)
  in
  (* names that cannot be paths do no harm to a document that is inserted *)
  let change doc = if unmatched = `Insert then fun before -> Modifier.apply (change doc) before else Modifier.apply (change doc) in
  (* whether there can be one like it: with 'fail' it has to be new, and nothing is like a document without an _id *)
  let is_sought doc = match matched with Fail -> false | _ -> not (List.mem "_id" on && Bson.get doc "_id" = None) in
  let one (key, doc) =
    let change = change doc in
    let found = is_sought doc && target.update key change in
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
