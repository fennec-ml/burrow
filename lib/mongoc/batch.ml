open Bson

type t = { way : Client.way; db : string; name : string; mixes : bool Atomic.t; wrote : Bson.t -> unit }
type kind = Inserts | Updates | Deletes

let kind : Backend.write -> kind = function Insert _ -> Inserts | Update _ | Replace _ -> Updates | Remove _ -> Deletes
let changes_several : Backend.write -> bool = function Update { multi; _ } | Remove { multi; _ } -> multi | Insert _ | Replace _ -> false
let upserts : Backend.write -> bool = function Update { upsert; _ } | Replace { upsert; _ } -> upsert | Insert _ | Remove _ -> false

(* ---- what goes into one command ---------------------------------------------------------------------------- *)

(* A command has to fit into 16 MB, and into it go no more than 100 000 writes. *)
let room = 16_000_000
let most = 100_000

type part = { first : Backend.write list; encoded : string list; others : Backend.write list }

(* The first writes, as many as go together, and always one. *)
let cut ~encode ~goes_along writes =
  let rec go n size part =
    match part.others with
    | w :: others when n < most && goes_along w ->
      let bytes = Codec.encode (encode w) in
      let size = size + String.length bytes + 8 (* its number and type *) in
      if n > 0 && size > room then part else go (n + 1) size { first = w :: part.first; encoded = bytes :: part.encoded; others }
    | _ -> part
  in
  let part = go 0 0 { first = []; encoded = []; others = writes } in
  { part with encoded = List.rev part.encoded }

(* what the server does once however often it hears of it *)
let once part : Client.kind = if List.exists changes_several part.first then Write else Once

(* ---- of one kind --------------------------------------------------------------------------------------------- *)

let filters = function [] -> [] | l -> [ ("arrayFilters", Array l) ]
let collated = Option.fold ~none:[] ~some:(fun collation -> [ ("collation", collation) ])

let statement ?collation : Backend.write -> Bson.t = function
  | Insert d -> d
  | Update { selector; change; multi; upsert; filters = f } ->
    Document ([ ("q", selector); ("u", change); ("multi", Bool multi); ("upsert", Bool upsert) ] @ filters f @ collated collation)
  | Replace { selector; document; upsert } -> Document ([ ("q", selector); ("u", document); ("upsert", Bool upsert) ] @ collated collation)
  | Remove { selector; multi } -> Document ([ ("q", selector); ("limit", Int (if multi then 0 else 1)) ] @ collated collation)

let of_kind t ~ordered kind part : Backend.written =
  let verb, list = match kind with Inserts -> ("insert", "documents") | Updates -> ("update", "updates") | Deletes -> ("delete", "deletes") in
  let command = Codec.assemble [ (verb, Value (String t.name)); ("ordered", Value (Bool ordered)); (list, Raws part.encoded) ] in
  let answer, _ = Client.send t.way (once part) ~db:t.db command in
  let n = Client.number answer "n" and modified = Client.number answer "nModified" in
  let place d = Client.number d "index" in
  let refused = List.map (fun d -> (place d, Client.refusal d)) (Client.list answer "writeErrors") in
  let upserted = List.filter_map (fun d -> Option.map (fun id -> (place d, id)) (get d "_id")) (Client.list answer "upserted") in
  let some = { Writes.nothing with refused } in
  match kind with
  | Inserts -> if n > 0 then t.wrote answer; { some with inserted = n }
  | Deletes -> if n > 0 then t.wrote answer; { some with removed = n }
  | Updates ->
    if modified > 0 || upserted <> [] then t.wrote answer;
    { some with matched = n - List.length upserted; modified; upserted }

let by_kind t ~ordered ?collation = function
  | [] -> (Writes.nothing, 0, [])
  | w :: _ as writes ->
    let part = cut ~encode:(statement ?collation) ~goes_along:(fun other -> kind other = kind w) writes in
    (of_kind t ~ordered (kind w) part, List.length part.first, part.others)

(* ---- of any kind, since MongoDB 8 ------------------------------------------------------------------------------ *)

let here = Int 0 (* the first of the collections that the command names *)

let operation ?collation : Backend.write -> Bson.t = function
  | Insert d -> Document [ ("insert", here); ("document", d) ]
  | Update { selector; change; multi; upsert; filters = f } ->
    Document
      ([ ("update", here); ("filter", selector); ("updateMods", change); ("multi", Bool multi); ("upsert", Bool upsert) ] @ filters f @ collated collation)
  | Replace { selector; document; upsert } ->
    Document ([ ("update", here); ("filter", selector); ("updateMods", document); ("upsert", Bool upsert) ] @ collated collation)
  | Remove { selector; multi } -> Document ([ ("delete", here); ("filter", selector); ("multi", Bool multi) ] @ collated collation)

let mixed t ~ordered ?collation writes =
  let part = cut ~encode:(operation ?collation) ~goes_along:(fun _ -> true) writes in
  let command =
    Codec.assemble
      [ ("bulkWrite", Value (Int 1)); ("ops", Raws part.encoded); ("nsInfo", Value (Array [ Document [ ("ns", String (t.db ^ "." ^ t.name)) ] ]));
        ("ordered", Value (Bool ordered)); ("errorsOnly", Value (Bool (not (List.exists upserts part.first)))) ]
  in
  let (answer, _) as first = Client.send t.way (once part) ~db:"admin" command in
  let upserted = ref [] and refused = ref [] in
  let look d =
    let place = Client.number d "idx" in
    if get d "code" <> None then refused := (place, Client.refusal d) :: !refused;
    Option.iter (fun id -> upserted := (place, id) :: !upserted) (Option.bind (get d "upserted") (fun d -> get d "_id"))
  in
  Client.read ~db:"admin" first (List.iter look);
  let number = Client.number answer in
  let written : Backend.written =
    { inserted = number "nInserted"; matched = number "nMatched"; modified = number "nModified"; removed = number "nDeleted";
      upserted = List.rev !upserted; refused = List.rev !refused }
  in
  if written.inserted + written.modified + written.removed + number "nUpserted" > 0 then t.wrote answer;
  (written, List.length part.first, part.others)

(* ------------------------------------------------------------------------------------------------------------------ *)

let write t ~ordered ?collation writes =
  let alike = match writes with [] -> true | w :: others -> List.for_all (fun other -> kind other = kind w) others in
  let one_kind_after_another () = Writes.in_parts ~ordered (by_kind t ~ordered ?collation) writes in
  if alike || not (Atomic.get t.mixes) then one_kind_after_another ()
  else
    try Writes.in_parts ~ordered (mixed t ~ordered ?collation) writes
    with Query.Refused.Refused (59, _) -> Atomic.set t.mixes false; one_kind_after_another ()
