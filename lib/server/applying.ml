open Burrow
open Query

let part name entry = Option.value ~default:(Bson.Document []) (Bson.get entry name)
let kind entry = Option.value ~default:"" (Bson.get_string entry "op")
let place entry = Collections.split "applyOps" (Option.value ~default:"" (Bson.get_string entry "ns"))
let entries (ask : Ask.t) = Fields.list ask.cmd ask.name

(* ---- the catalog ------------------------------------------------------------------------------------------------- *)

let commands =
  Named.of_list
    [ ("create", Creating.create); ("collMod", Altering.change); ("convertToCapped", Altering.cap); ("drop", Collections.drop);
      ("dropDatabase", Collections.drop_database); ("renameCollection", Collections.rename); ("dropIndexes", Indexes.drop) ]

let command_of entry = match part "o" entry with Document ((name, v) :: _) -> (name, v) | _ -> ("", Null)

(* a rename says both names as a whole, and is asked of admin *)
let as_command (ask : Ask.t) ~db cmd =
  let name = match Bson.fields cmd with (name, _) :: _ -> name | [] -> "" in
  { ask with db = (if name = "renameCollection" then "admin" else db); name; cmd; retry = None }

(* what is there already, or is gone already, needs nothing more *)
let was_done = function 26 | 27 | 48 -> true | _ -> false

let change_catalog ask entry =
  let name, _ = command_of entry in
  let uuid = Option.fold ~none:[] ~some:(fun uuid -> [ ("uuid", uuid) ]) (Bson.get entry "ui") in
  (* one that is passing gets another name soon *)
  let cmd = Bson.Document (List.remove_assoc "temp" (Bson.fields (part "o" entry)) @ uuid) in
  match Named.find_opt commands name with
  | Some run -> ( try ignore (run (as_command ask ~db:(fst (place entry)) cmd)) with Refused.Refused (code, _) when was_done code -> ()); true
  | None ->
    if List.mem name [ "createIndexes"; "startIndexBuild"; "commitIndexBuild"; "abortIndexBuild" ] then
      Refused.refuse 115 "The %s operation is not supported in applyOps mode" name;
    Refused.refuse 2 "Enumeration value '%s' for field 'commandString' is not a valid value." name

(* ---- a document ---------------------------------------------------------------------------------------------------- *)

let update e tx c key o =
  let put change = (Engine.update e ~tx c ~multi:false ~upsert:false key change).matched > 0 in
  match (Bson.get o "diff", Engine.find_one e ~tx c key) with
  | None, _ -> put (Document (List.filter (fun (name, _) -> name <> "$v") (Bson.fields o)))
  | Some _, None -> false
  | Some diff, Some doc -> (
    match Delta.apply diff doc with
    | changed -> put changed
    (* it has been changed since by an entry that comes later, and so it has this already *)
    | exception Invalid_argument _ -> true)

let change_document (ask : Ask.t) entry =
  let op = kind entry and o = part "o" entry and db, name = place entry in
  let ask = { ask with db } and what = match op with "i" -> "insert" | "u" -> "update" | _ -> "delete" in
  let key =
    match Bson.get (if op = "u" then part "o2" entry else o) "_id" with
    (* it is this one, also if it looks like a condition *)
    | Some id -> Bson.doc [ ("_id", Bson.doc [ ("$eq", id) ]) ]
    | None -> Refused.refuse 4 "Failed to apply %s due to missing _id: %s" what (Message.value entry)
  in
  (* It was accepted once, and is written as it was. *)
  let as_it_is tx f = Engine.unchecked tx (fun tx -> Engine.verbatim tx f) in
  let is_another c = match Bson.get entry "ui" with Some (Binary { data; _ }) -> data <> Engine.uuid c | _ -> false in
  match Ask.existing ask name with
  | Some (_, c) when is_another c -> false
  | Some (e, c) ->
    let write tx =
      match op with
      | "u" -> update e tx c key o
      | "i" -> ignore (Engine.update e ~tx c ~multi:false ~upsert:true key o); true
      | _ -> ignore (Engine.remove e ~tx c key); true
    in
    Writing.as_one ask (Writing.into ask name) (fun tx -> as_it_is tx write)
  | None when op = "d" -> true
  | None -> Refused.refuse 26 "cannot apply insert or update operation on a non-existent namespace %s.%s: %s" db name (Message.value entry)

(* ---- all of them -------------------------------------------------------------------------------------------------------- *)

let rec is_allowed (ask : Ask.t) entry =
  let check ~db cmd = let ask = as_command ask ~db cmd in Access.check ask ~name:ask.name in
  let nothing = Bson.doc [] in
  match (kind entry, command_of entry) with
  | "c", ("applyOps", Array entries) -> List.iter (is_allowed ask) entries
  | "c", (name, _) -> if Named.find_opt commands name <> None then check ~db:(fst (place entry)) (part "o" entry)
  | (("i" | "u" | "d") as op), _ ->
    let db, name = place entry in
    let statement = [ ("q", nothing); ("u", nothing); ("upsert", Bson.Bool (op = "i")) ] in
    let command, statements = if op = "d" then ("delete", "deletes") else ("update", "updates") in
    check ~db (Bson.doc [ (command, String name); (statements, Array [ Bson.doc statement ]) ])
  | _ -> ()

let rec databases_of entry =
  match (kind entry, command_of entry) with
  | "n", _ -> []
  | "c", ("applyOps", Array entries) -> List.concat_map databases_of entries
  | _ -> [ fst (place entry) ]

let databases ask = List.sort_uniq String.compare (List.concat_map databases_of (entries ask))

let rec all ask entries =
  let answer results = [ ("applied", Bson.Int (List.length results)); ("results", Array (List.rev_map Bson.bool results)) ] in
  let apply results entry =
    if kind entry = "n" then results
    else
      match one ask entry with
      | result -> result :: results
      | exception e -> ( match Answer.error e with Some e -> raise (Answer.Failed { e with more = e.more @ answer (false :: results) }) | None -> raise e)
  in
  let results = List.fold_left apply [] entries in
  if List.mem false results then raise (Answer.Failed { code = 8; why = "applyOps had one or more errors applying ops"; more = answer results });
  answer results

and one ask entry =
  match (kind entry, command_of entry) with
  | "c", ("applyOps", Array entries) -> ignore (all ask entries); true
  | "c", _ -> change_catalog ask entry
  | ("i" | "u" | "d"), _ -> change_document ask entry
  | other, _ -> Refused.refuse 2 "Enumeration value '%s' for field 'OplogEntryBase.op' is not a valid value." other

let run ask =
  let entries = entries ask in
  List.iter (is_allowed ask) entries;
  Answer.values (all ask entries)
