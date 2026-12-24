open Burrow
open Query

type did = Retries.result = { n : int; modified : int; upserted : Bson.t option }
type into = { engine : Engine.t; collection : Engine.collection; ns : string }
type statement = { index : int; what : string; into : into; several : bool; run : Engine.session -> did }
type outcome = { did : (int * did) list; errors : (int * Answer.error) list; again : int list }

let nothing = { did = []; errors = []; again = [] }

let into ask name =
  let engine = Ask.engine ask in
  { engine; collection = Engine.collection engine (Ask.to_write ask name); ns = Ask.namespace ask name }

(* ---- what goes wrong ---------------------------------------------------------------------------------- *)

(* What is taken there is an entry, which with a collation has sort keys instead of texts. A clustered collection has no index on [_id], and
   MongoDB does not name one. *)
let duplicate into ((spec : Key.spec), key) : Answer.error =
  let entry = List.map (Collation.entry spec.collation) key in
  let is_key = function Bson.String _ -> Option.is_some spec.collation | _ -> false in
  let shown how =
    let one : Bson.t -> Bson.t = function String s as v when is_key v -> String (how s) | v -> v in
    Bson.Document (Key.named spec (List.map one entry))
  in
  let clustered = match Engine.kind into.collection with Clustered _ -> spec.name = "_id_" | _ -> false in
  let collation = Option.map Collation.to_bson spec.collation in
  let index = (if clustered then "" else " index: " ^ spec.name) ^ Option.fold ~none:"" ~some:(fun c -> " collation: " ^ Message.value c) collation in
  { code = Refused.duplicate_key;
    why =
      Printf.sprintf "E11000 duplicate key error collection: %s%s dup key: %s%s" into.ns index (Message.value (shown Message.sort_key))
        (if clustered then " found value: {}" else "");
    more =
      [ ("keyPattern", spec.keys); ("keyValue", shown Message.hex) ]
      @ (if List.exists is_key entry then [ ("hexEncoded", Bson.Array (List.map (fun v -> Bson.Bool (is_key v)) entry)) ] else [])
      @ Option.fold ~none:[] ~some:(fun c -> [ ("collation", c) ]) collation
      @ if clustered then [ ("foundValue", Bson.Document []) ] else [] }

let of_the_command = [ 50; 91; 112; 246; 251; 290; 11601; 14031 ]

(* What was understood, and went wrong when it was done. *)
exception While of string * exn

(* No index for a text or a place, or a view: what is found before anything is done. *)
let before_it = [ 27; 166; 291 ]

(* An update that somebody ends, or the clock, says what it was. *)
let ended = [ 50; 290; 11600; 11601 ]

let itself = function
  | While ("update", Refused.Refused (code, why)) when List.mem code ended ->
    Refused.Refused (code, "Plan executor error during update :: caused by :: " ^ why)
  | While (_, e) -> e
  | e -> e

(* Only after a refusal [read] says, by reading the statement again, whether it was about that. *)
let doing what ~read f =
  let understood () = match read () with () -> true | exception Refused.Refused _ -> false in
  try f () with Refused.Refused (code, _) as e when (not (List.mem code before_it)) && understood () -> raise (While (what, e))

let rule into = Option.value ~default:(Bson.Document []) (Option.bind (Engine.validation into.collection) Validation.rule)

let misfit (ask : Ask.t) into index ~taken document =
  Seen.misfit ask.seen { index; ns = into.ns; document; rule = rule into; collation = Engine.collation into.collection; taken }

let is_told into = match Engine.validation into.collection with Some rule -> Validation.is_told rule | None -> false

let warned (ask : Ask.t) into index f tx =
  if is_told into then begin
    Seen.no_misfits ask.seen index;
    Engine.on_misfit tx (misfit ask into index ~taken:true) f
  end
  else f tx

let invalid ask into index doc : Answer.error =
  if is_told into then misfit ask into index ~taken:false doc;
  { code = Refused.failed_validation; why = "Document failed validation";
    more = [ ("errInfo", Misfit.info ?collation:(Engine.collation into.collection) ~rule:(rule into) doc) ] }

let rec refusal ask into index tx e =
  match (e, Engine.clash tx, Engine.invalid tx) with
  | While (what, e), _, _ ->
    let told (e : Answer.error) = { e with why = Printf.sprintf "Plan executor error during %s :: caused by :: %s" what e.why } in
    Option.map told (refusal ask into index tx e)
  | Refused.Refused (11000, _), Some clash, _ -> Some (duplicate into clash)
  | Refused.Refused (121, _), _, Some doc -> Some (invalid ask into index doc)
  | Refused.Refused (166, _), _, _ -> Some { code = 166; why = Printf.sprintf "Namespace %s is a view, not a collection" into.ns; more = [] }
  | e, _, _ -> ( match Answer.error e with Some e when not (List.mem e.code of_the_command) -> Some e | _ -> None)

(* For a statement that is alone in its command: what it wrote before it was refused goes with the transaction. *)
let explained ask into ?(index = 0) f tx =
  try warned ask into index f tx with e -> ( match refusal ask into index tx e with Some e -> raise (Answer.Failed e) | None -> raise (itself e))

(* ---- doing them ------------------------------------------------------------------------------------------- *)

type state = {
  left : statement list;
  outcome : outcome;
  runs : Retries.run list;
  held : Engine.holder option; (* for whom the next one has to wait *)
}

let one (ask : Ask.t) tx state s =
  let outcome = state.outcome in
  match Retries.find state.runs s.index with
  | Some did -> { state with outcome = { outcome with did = (s.index, did) :: outcome.did; again = s.index :: outcome.again } }
  | None -> (
    (* one that changes several documents can be refused after some of them *)
    let is_apart = ask.transaction = None && (s.several || Engine.is_heeding tx) in
    let run () =
      let run = warned ask s.into s.index s.run in
      match if is_apart then Engine.part tx run else run tx with
      | did -> Ok did
      | exception e -> ( match refusal ask s.into s.index tx e with Some e -> Error e | None -> raise (itself e))
    in
    match Seen.statement ask.seen s.index run with
    | Ok did ->
      let runs = if ask.retry = None then [] else Retries.add state.runs s.index did in
      { state with runs; outcome = { outcome with did = (s.index, did) :: outcome.did } }
    | Error e -> { state with outcome = { outcome with errors = (s.index, e) :: outcome.errors } })

(* While others wait to write, these make room for them. *)
let turn = 0.02

let some (ask : Ask.t) engine ~ordered state tx =
  let began = Unix.gettimeofday () in
  let rec go state =
    match state.left with
    | [] -> state
    | _ when ordered && state.outcome.errors <> [] -> { state with left = [] }
    | s :: left -> (
      match one ask tx state s with
      | exception Engine.Held holder -> { state with held = Some holder }
      | state ->
        let state = { state with left } in
        if left <> [] && ask.transaction = None && Engine.others_wait engine && Unix.gettimeofday () -. began > turn then state else go state)
  in
  let after = go state in
  Option.iter
    (fun (r : Ask.retry) -> if after.runs != state.runs then Retries.remember engine tx ~session:(Option.get ask.session) r.number (Statements after.runs))
    ask.retry;
  after

(* a table is made in a transaction of its own *)
let is_new ?tx into = Engine.collection_opt into.engine ?tx (Engine.name into.collection) = None

let checked (ask : Ask.t) f tx =
  let unless name way f tx = if Fields.flag ask.cmd name then way tx f else f tx in
  unless "bypassDocumentValidation" Engine.unchecked (unless "bypassEmptyTsReplacement" Engine.verbatim f) tx

(* in a transaction there is nobody else *)
let once (ask : Ask.t) ?(alone = false) ~heeds into f =
  if ask.transaction <> None then Engine.together into.engine (checked ask f)
  else
    Running.in_turn ask.running (fun come -> Engine.together into.engine ~alone:(alone || is_new into) ~heeds (fun tx -> come (); checked ask f tx))

let wait (ask : Ask.t) what holder = try Heed.await ask holder with e -> raise (itself (While (what, e)))
let together ask ?alone what into f = Heed.writing (wait ask what) (fun ~heeds -> once ask ?alone ~heeds into f)
let as_one ask ?(what = "") into f = together ask ~alone:true what into (explained ask into f)

let alone (ask : Ask.t) s outcome =
  let run () =
    match together ask s.what s.into (explained ask s.into ~index:s.index s.run) with did -> Ok did | exception Answer.Failed e -> Error e
  in
  match Seen.statement ask.seen s.index run with
  | Ok did -> { outcome with did = (s.index, did) :: outcome.did }
  | Error e -> { outcome with errors = (s.index, e) :: outcome.errors }

let before (ask : Ask.t) engine =
  match Ask.done_before ask engine with
  | Some (Statements runs) -> runs
  | Some _ -> Refused.refuse 217 "a write with this number was done before, and it was another one"
  | None -> []

(* of one database *)
let here (ask : Ask.t) engine ~ordered statements outcome =
  (* after any mistake a transaction is over *)
  let ordered = ordered || ask.transaction <> None in
  let rec go times state =
    match state.left with
    | [] -> state
    | first :: _ -> (
      let new_one = if ask.transaction = None then List.find_opt (fun s -> is_new s.into) state.left else None in
      let into = (Option.value ~default:first new_one).into in
      let after = once ask ~heeds:(times > 0) into (some ask engine ~ordered { state with held = None }) in
      match after.held with
      | None -> go times after
      | Some holder -> wait ask (List.hd after.left).what holder; go (times - 1) after)
  in
  (go Heed.most { left = statements; outcome; runs = before ask engine; held = None }).outcome

let run (ask : Ask.t) ~ordered statements =
  let rec go outcome = function
    | [] -> outcome
    | _ when ordered && outcome.errors <> [] -> outcome
    | [ s ] when ask.transaction = None && ask.retry = None -> alone ask s outcome
    | s :: _ as statements ->
      let same, others = List.partition (fun o -> o.into.engine == s.into.engine) statements in
      (* in their order, if it matters *)
      let same, others =
        if ordered && others <> [] then
          let rec first = function o :: rest when o.into.engine == s.into.engine -> let a, b = first rest in (o :: a, b) | rest -> ([], rest) in
          first statements
        else (same, others)
      in
      go (here ask s.into.engine ~ordered same outcome) others
  in
  go nothing statements

(* ---- each of them -------------------------------------------------------------------------------------------- *)

(* What leaves a capped collection depends on all that came before, which others may add to. *)
let only_outside (ask : Ask.t) into refuse = match Engine.kind into.collection with Capped _ when ask.transaction <> None -> refuse into.ns | _ -> ()

let not_in_a_transaction ns =
  Refused.refuse 263 "Collection '%s' is a capped collection. Writes in transactions are not allowed on capped collections." ns

(* and in which bucket something goes, on those that are there. This ends the command. *)
let check_series (ask : Ask.t) into refuse = match Engine.kind into.collection with Series _ when ask.transaction <> None -> refuse () | _ -> ()

let no_measurement (ask : Ask.t) into () =
  Refused.refuse 263 "time-series insert %sfailed: %s :: caused by :: Cannot insert into a time-series collection in a multi-document transaction: %s"
    (if ask.name = "bulkWrite" then "in bulkWrite " else "") into.ns into.ns

let not_several (ask : Ask.t) into what () =
  Refused.refuse 263 "Cannot perform a multi %s inside of a multi-document transaction on a time-series collection: %s.system.buckets.%s" what ask.db
    (Engine.name into.collection)

(* MongoDB's tools copy a time series as it lies in a mongod, packed in buckets. Those that Burrow wrote before it did so have measurements. *)
let is_bucket (ask : Ask.t) into doc =
  Ask.is_raw ask into.collection && match Engine.kind into.collection with Series series -> Bson.get doc series.time = None | _ -> false

let inserted = { n = 1; modified = 0; upserted = None }
let made_id () = Bson.Object_id (Id.object_id ())

let put_in (ask : Ask.t) into index ~several put =
  Counts.add ask.server.counts Insert 1;
  check_series ask into (no_measurement ask into);
  let run tx =
    Running.step ask.running;
    only_outside ask into not_in_a_transaction;
    put tx (if Profiles.any ask.server.profiles then Some (Ask.effort ask) else None);
    inserted
  in
  { index; what = "insert"; into; several; run }

let insert ask into index doc =
  if is_bucket ask into doc then put_in ask into index ~several:true (fun tx effort -> Engine.insert_raw into.engine ~tx ?effort into.collection doc)
  else put_in ask into index ~several:false (fun tx effort -> ignore (Engine.insert into.engine ~tx ?effort ~make_id:made_id into.collection doc))

let insert_encoded ask into index doc =
  if Ask.is_raw ask into.collection then insert ask into index (Codec.decode doc)
  else put_in ask into index ~several:false (fun tx effort -> Engine.insert_encoded into.engine ~tx ?effort ~make_id:made_id into.collection doc)

type change = {
  selector : Bson.t;
  change : Bson.t;
  multi : bool;
  upsert : bool;
  sort : Bson.t;
  filters : Bson.t list;
  hint : Bson.t option;
  constants : Bson.t;
}

(* what to look for and in which order; an index of a collection that is not there may be named *)
let hinted into tx hint selector sort =
  if hint = None || is_new ~tx into then (None, selector, sort)
  else begin
    Hint.check_for hint selector;
    (Hint.name ~tx into.collection hint, selector, Hint.order hint sort)
  end

let before_that check s = { s with run = (fun tx -> check (); s.run tx) }
let if_meant ask name said s = if Fields.there said Meant.name then before_that (fun () -> Meant.check ask name said) s else s
let is_pipeline = function Bson.Array _ -> true | _ -> false
let not_again (ask : Ask.t) what = if ask.retry <> None then Refused.refuse 72 "Cannot use (or request) retryable writes with %s" what

(* what [said] is read with, a statement of the command: if something is wrong with that, it alone is refused *)
let vars ask into said tx =
  Ask.no_view ask into.collection;
  if Ask.is_raw ask into.collection then Ask.refuse_option "rawData";
  Ask.vars ask ~tx ~of_:(into.engine, into.collection) said

(* what a pipeline can name: constants of the statement before those of the command *)
let with_constants u vars =
  match Bson.fields u.constants with
  | [] -> vars
  | _ when not (is_pipeline u.change) -> Refused.refuse 51198 "Constant values may only be specified for pipeline updates"
  | constants ->
    let constant (name, v) = Variables.check name; (name, ref v) in
    Vars.and_ ~fixed:true (List.map constant constants) vars

let read_selector ~vars ?(sort = Bson.Document []) selector =
  ignore (Sorter.compile ~vars sort);
  Matcher.compile ~vars selector

let read_update ~vars ?filters ~upsert ~sort selector change =
  let selector = read_selector ~vars ~sort selector in
  ignore (Modifier.compile ~vars ?filters change);
  if upsert then Modifier.check_upsert selector

let update (ask : Ask.t) into ~said index u =
  Counts.add ask.server.counts Update 1;
  if u.multi then check_series ask into (not_several ask into "update");
  let run tx =
    only_outside ask into not_in_a_transaction;
    if u.multi then not_again ask "multi=true";
    if u.multi && not (is_pipeline u.change || match u.change with Document ((name, _) :: _) -> Bson.is_operator_key name | _ -> false) then
      Refused.refuse 9 "multi update is not supported for replacement-style update";
    if u.filters <> [] && is_pipeline u.change then Refused.refuse 9 "arrayFilters may not be specified for pipeline-style updates";
    let vars = with_constants u (vars ask into said tx) and filters = if u.filters = [] then None else Some u.filters in
    let hint, within, sort = hinted into tx u.hint u.selector u.sort in
    let selector = if u.upsert then u.selector else within in
    let read () = read_update ~vars ?filters ~upsert:u.upsert ~sort u.selector u.change in
    let r =
      doing "update" ~read (fun () ->
          Engine.update into.engine ~tx ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ?hint into.collection ~multi:u.multi ~upsert:u.upsert ~sort ?filters ~vars
            ~make_id:made_id selector u.change)
    in
    { n = (if r.upserted = None then r.matched else 1); modified = r.modified; upserted = r.upserted }
  in
  { index; what = "update"; into; several = u.multi; run }

let delete (ask : Ask.t) into ~said index ~selector ~multi ~hint =
  Counts.add ask.server.counts Delete 1;
  if multi then check_series ask into (not_several ask into "delete");
  let run tx =
    only_outside ask into (Refused.refuse 20 "Cannot remove from a capped collection in a multi-document transaction: %s");
    if multi then not_again ask "limit=0";
    let vars = vars ask into said tx and pace = Ask.pace ask and effort = Ask.effort ask in
    let hint, selector, sort = hinted into tx hint selector (Document []) in
    let read () = ignore (read_selector ~vars selector) in
    let n =
      doing "delete" ~read @@ fun () ->
      if multi || sort = Document [] then Engine.remove into.engine ~tx ~pace ~effort ?hint ~multi ~vars into.collection selector
      else (* the first of them, or the last, as they lie *)
        let _, _, r = Engine.find_and_modify into.engine ~tx ~pace ~effort ~sort ~vars into.collection selector `Remove in
        r.matched
    in
    { n; modified = 0; upserted = None }
  in
  { index; what = "delete"; into; several = multi; run }

(* ---- the commands ----------------------------------------------------------------------------------------------- *)

let shared = Fields.[ ("ordered", Flag); ("bypassDocumentValidation", Truth); ("bypassEmptyTsReplacement", Flag) ]
let is_ordered (ask : Ask.t) = Fields.flag ~default:true ask.cmd "ordered"

let not_too_many statements =
  let n = List.length statements in
  if n = 0 || n > Status.largest_batch then
    Refused.refuse 16 "Write batch sizes must be between 1 and %d. Got %d operations." Status.largest_batch n;
  statements

let batch (ask : Ask.t) name = not_too_many (Fields.list ask.cmd name)

(* An answer has to fit into a message: of very many errors the later ones have their number only. *)
let most_told = 1024 * 1024

let errors (outcome : outcome) =
  let told = ref 0 in
  let one (index, (e : Answer.error)) =
    told := !told + String.length e.why;
    Bson.Document (("index", Bson.Int index) :: Answer.fields (if !told > most_told then { e with why = ""; more = [] } else e))
  in
  match List.rev outcome.errors with [] -> [] | errors -> [ ("writeErrors", Bson.Array (List.map one errors)) ]

let again outcome = match List.rev outcome.again with [] -> [] | l -> [ ("retriedStmtIds", Bson.Array (List.map (fun i -> Bson.Int i) l)) ]
let total outcome f = Bson.Int (List.fold_left (fun n (_, did) -> n + f did) 0 outcome.did)

(* the statements of a command that names one collection *)
let run_all (ask : Ask.t) statement docs =
  let meant = if_meant ask (Ask.collection ask) ask.cmd in
  run ask ~ordered:(is_ordered ask) (List.mapi (fun index doc -> meant (statement index doc)) docs)

let insert_fields = shared @ Fields.[ Meant.field; ("documents", Each Object) ]

let insert_all (ask : Ask.t) =
  let into = into ask (Ask.collection ask) in
  let outcome =
    if ask.documents = [] then run_all ask (insert ask into) (batch ask "documents") else run_all ask (insert_encoded ask into) (not_too_many ask.documents)
  in
  Answer.values ([ ("n", total outcome (fun did -> did.n)) ] @ errors outcome @ again outcome)

let update_statement =
  Fields.(make ~needed:[ "q"; "u" ]
    [ ("q", Object); ("u", Any); ("c", Object); ("arrayFilters", Each Object); ("multi", Flag); ("upsert", Flag); ("upsertSupplied", Flag); ("collation", Object);
      ("sort", Object); ("hint", Any) ])

let update_fields = shared @ Fields.[ Meant.field; ("updates", Each (Part update_statement)); ("let", Object) ]

let changes_of what = function
  | Some (Bson.Document _ as change) -> change
  | Some (Array stages as change) ->
    let is_stage = function Bson.Document _ -> true | _ -> false in
    if List.for_all is_stage stages then change else Refused.refuse 14 "Each element of the 'pipeline' array must be an object"
  | _ -> Refused.refuse 9 "%s argument must be either an object or an array" what

let in_updates = [ "$set"; "$unset"; "$addFields"; "$project"; "$replaceRoot"; "$replaceWith" ]

(* A name that no stage has ends the command. All else is about its statement alone, and comes up when that is done. *)
let check_stage : Bson.t -> unit = function
  | Document [ (name, _) ] when List.mem name in_updates -> ()
  | Document [ _ ] as stage -> ( match Aggregate.compile [ stage ] with _ -> () | exception Refused.Refused (code, _) when code <> 40324 -> ())
  | _ -> Refused.refuse 40323 "A pipeline stage specification object must contain exactly one field."

let check_change u =
  Hint.check u.hint;
  if u.multi && u.sort <> Document [] then Refused.refuse 9 "Cannot specify sort with multi=true";
  match u.change with Array stages -> List.iter check_stage stages | _ -> ()

let update_all (ask : Ask.t) =
  let into = into ask (Ask.collection ask) in
  let statement index s =
    let u =
      { selector = Fields.object_ s "q"; change = changes_of "Update" (Bson.get s "u"); multi = Fields.flag s "multi"; upsert = Fields.flag s "upsert";
        sort = Fields.object_ s "sort"; filters = Fields.list s "arrayFilters"; hint = Bson.get s "hint"; constants = Fields.object_ s "c" }
    in
    check_change u;
    update ask into ~said:s index u
  in
  let outcome = run_all ask statement (batch ask "updates") in
  let upserted (index, did) = Option.map (fun id -> Bson.doc [ ("index", Int index); ("_id", id) ]) did.upserted in
  let upserted = match List.filter_map upserted (List.rev outcome.did) with [] -> [] | l -> [ ("upserted", Bson.Array l) ] in
  Answer.values
    ([ ("n", total outcome (fun did -> did.n)) ] @ errors outcome @ again outcome @ upserted @ [ ("nModified", total outcome (fun did -> did.modified)) ])

let delete_statement =
  Fields.(make ~needed:[ "q"; "limit" ] [ ("q", Object); ("limit", Any); ("collation", Object); ("hint", Any) ])

let delete_fields = shared @ Fields.[ Meant.field; ("deletes", Each (Part delete_statement)); ("let", Object) ]

let delete_all (ask : Ask.t) =
  let into = into ask (Ask.collection ask) in
  let statement index s =
    let limit = Bson.get s "limit" and hint = Bson.get s "hint" in
    let multi =
      match Option.bind limit Bson.as_float with
      | Some 0. | None -> true
      | Some 1. -> false
      | Some _ -> Refused.refuse 9 "The limit field in delete objects must be 0 or 1. Got %s" (Message.value (Option.get limit))
    in
    Hint.check hint;
    delete ask into ~said:s index ~selector:(Fields.object_ s "q") ~multi ~hint
  in
  let outcome = run_all ask statement (batch ask "deletes") in
  Answer.values ([ ("n", total outcome (fun did -> did.n)) ] @ errors outcome @ again outcome)

(* ---- one document, and what it was -------------------------------------------------------------------------------- *)

let find_and_modify_fields =
  Fields.[ ("query", Object); ("sort", Object); ("fields", Object); ("update", Any); ("new", Truth); ("upsert", Truth); ("remove", Truth); ("arrayFilters", List);
           ("collation", Object); ("hint", Any); ("let", Object); ("bypassDocumentValidation", Truth); ("bypassEmptyTsReplacement", Flag) ]

let changed (ask : Ask.t) into tx =
  let cmd = ask.cmd in
  let vars = vars ask into cmd tx in
  let flag = Fields.flag cmd and c = into.collection in
  let filters = match Fields.list cmd "arrayFilters" with [] -> None | l -> Some l in
  let query = Fields.object_ cmd "query" and sort = Fields.object_ cmd "sort" and fields = Fields.object_ cmd "fields" in
  let shown = Observer.query ~vars:{ vars with meta = Scored.lost } (Backend.query ~selector:query ~sort ~fields ()) in
  let show = Observer.project_changed ~after:(flag "new") shown in
  let hint, selector, sort = hinted into tx (Bson.get cmd "hint") query sort in
  let what = if flag "remove" then `Remove else `Update (changes_of "Update" (Bson.get cmd "update")) in
  let read () =
    match what with
    | `Remove -> ignore (read_selector ~vars ~sort query)
    | `Update change -> read_update ~vars ?filters ~upsert:(flag "upsert") ~sort query change
  in
  doing "findAndModify" ~read @@ fun () ->
  let before, after, r =
    Engine.find_and_modify into.engine ~tx ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ?hint ~sort ~fields ~upsert:(flag "upsert") ?filters ~vars
      ~make_id:made_id c selector what
  in
  let value = Option.fold ~none:Bson.Null ~some:show (if flag "new" then after else before) in
  let last =
    [ ("n", Bson.Int (if r.upserted <> None then 1 else r.matched)) ]
    @ (if flag "remove" then [] else [ ("updatedExisting", Bson.Bool (r.matched > 0)) ])
    @ match r.upserted with Some id -> [ ("upserted", id) ] | None -> []
  in
  (r.matched > 0 || r.upserted <> None, [ ("lastErrorObject", Bson.Document last); ("value", value) ])

let check_find_and_modify cmd =
  let flag = Fields.flag cmd in
  if flag "remove" then begin
    if Fields.there cmd "update" then Refused.refuse 9 "Cannot specify both an 'update' and 'remove'=true";
    if flag "upsert" then Refused.refuse 9 "Cannot specify both 'upsert'=true and 'remove'=true";
    if flag "new" then Refused.refuse 9 "Cannot specify both 'new'=true and 'remove'=true; 'remove' always returns the deleted document"
  end
  else if Bson.get cmd "update" = None then Refused.refuse 9 "Either an update or remove=true must be specified";
  if List.mem "sortKey" (Scored.asked (Fields.object_ cmd "fields")) then
    Refused.refuse 2 "Cannot use a $meta sortKey projection in findAndModify commands."

let find_and_modify (ask : Ask.t) =
  let cmd = ask.cmd in
  check_find_and_modify cmd;
  Hint.check (Bson.get cmd "hint");
  let into = into ask (Ask.collection ask) in
  let work tx =
    only_outside ask into not_in_a_transaction;
    let done_, answer = changed ask into tx in
    Option.iter
      (fun (r : Ask.retry) -> if done_ then Retries.remember into.engine tx ~session:(Option.get ask.session) r.number (Answer (Document answer)))
      ask.retry;
    answer
  in
  match Ask.done_before ask into.engine with
  | None -> Answer.values (together ask "findAndModify" into (explained ask into work))
  | Some (Answer answer) -> Answer.values (Bson.fields answer @ [ ("retriedStmtId", Bson.Int 0) ])
  | Some _ -> Refused.refuse 217 "a write with this number was done before, and it was another one"
