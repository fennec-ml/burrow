open Burrow
open Query

let shared = Fields.[ ("hint", Any); ("collation", Object) ]

(* ---- find ------------------------------------------------------------------------------------------ *)

let find_fields =
  shared
  @ Fields.[ ("skip", Count); ("limit", Count); ("batchSize", Count); ("let", Object) ]
  @ Fields.(not_null
      [ ("filter", Object); ("projection", Object); ("sort", Object); ("collation", Object); ("singleBatch", Flag); ("min", Object); ("max", Object);
        ("returnKey", Flag); ("showRecordId", Flag); ("tailable", Flag); ("awaitData", Flag); ("noCursorTimeout", Flag); ("allowPartialResults", Flag);
        ("allowDiskUse", Flag); ("oplogReplay", Flag); ("mirrored", Flag) ])

(* most have none of these, and are looked through once *)
let not_there cmd = List.iter (function (("returnKey" | "showRecordId") as name), v when Expr.truthy v -> Ask.refuse_option name | _ -> ()) (Bson.fields cmd)

(* which a pipeline cannot do, and so not what is made by one *)
let not_on_a_view cmd =
  let refuse name = Refused.refuse 168 "Option %s not supported in aggregation." name in
  if Fields.flag cmd "tailable" then Refused.refuse 168 "Tailable cursors are not supported in aggregation.";
  if List.exists (fun name -> Scored.is_asked (Fields.object_ cmd name)) [ "projection"; "sort" ] then Scored.refuse "textScore";
  List.iter (fun name -> if Fields.there cmd name && Fields.object_ cmd name <> Document [] then refuse name) [ "min"; "max" ];
  List.iter (fun name -> if Fields.flag cmd name then refuse name) [ "returnKey"; "showRecordId"; "noCursorTimeout"; "allowPartialResults" ]

(* a [$text] needs an index, and nothing has one there *)
let no_texts (ask : Ask.t) name selector =
  if Text_index.is_asked_in selector then Refused.refuse 27 "text index required for $text query (no such collection '%s')" (Ask.namespace ask name)

(* nor is a text waited for *)
let no_tail_of_texts (ask : Ask.t) c =
  if Text_index.is_asked_in (Fields.object_ ask.cmd "filter") && Fields.object_ ask.cmd "sort" = Document [] then
    if List.exists (fun (spec : Key.spec) -> Option.is_some spec.text) (Engine.indexes c) then Refused.refuse 2 "text and tailable cursor not allowed in same query"
    else Refused.refuse 27 "text index required for $text query"

let check_capped (ask : Ask.t) c =
  match Engine.kind c with
  | Capped _ -> ()
  | _ ->
    Refused.refuse 2 "error processing query: ns=%sTree: %s\nSort: {}\nProj: %s\n tailable cursor requested on non capped collection"
      (Ask.namespace ask (Engine.name c)) (match Fields.object_ ask.cmd "filter" with Document [] -> "$and" | filter -> Shown.value filter)
      (Shown.value (Fields.object_ ask.cmd "projection"))

let check_tail (ask : Ask.t) =
  let cmd = ask.cmd in
  let is_natural = function Bson.Document [ ("$natural", v) ] -> Bson.as_float v = Some 1. | _ -> false in
  let backwards = Hint.is_natural (Fields.object_ cmd "hint") && not (is_natural (Fields.object_ cmd "hint")) in
  if backwards || not (Fields.object_ cmd "sort" = Document [] || is_natural (Fields.object_ cmd "sort")) then
    Refused.refuse 2 "cannot use tailable option with a sort other than {$natural: 1}";
  if Fields.flag cmd "singleBatch" then Refused.refuse 2 "cannot use tailable option with the 'singleBatch' option";
  if ask.place <> None then Refused.refuse 72 "It is illegal to open a tailable cursor in a transaction"

let check_find (ask : Ask.t) found =
  let cmd = ask.cmd in
  let tailable = Fields.flag cmd "tailable" in
  if Fields.flag cmd "awaitData" && not tailable then Refused.refuse 9 "Cannot set 'awaitData' without also setting 'tailable'";
  Hint.check (Bson.get cmd "hint");
  match found with
  | Some (_, c) when Staged.is_made ask c -> not_on_a_view cmd; no_texts ask (Engine.name c) (Fields.object_ cmd "filter")
  | Some (_, c) -> not_there cmd; if tailable then begin no_tail_of_texts ask c; check_tail ask; check_capped ask c end
  | None -> not_there cmd; if tailable then check_tail ask

let find (ask : Ask.t) =
  let cmd = ask.cmd in
  let name = Ask.collection ask in
  let ns = Ask.namespace ask name and hint = Bson.get cmd "hint" in
  let found = Ask.existing ask name in
  check_find ask found;
  let vars = Ask.vars ask ?of_:found cmd in
  let sort = Fields.object_ cmd "sort" and filter = Fields.object_ cmd "filter" and fields = Fields.object_ cmd "projection" in
  let skip = Fields.number cmd "skip" and limit = Fields.number cmd "limit" and min, max = Hint.keys cmd in
  let first source =
    let docs = Option.value ~default:Batches.usual (Fields.number cmd "batchSize") in
    let by = match source with Cursors.(Piped _ | Ready _) -> "aggregate" | _ -> ask.name in
    Batches.first ask ~ns ~by ~only:(Fields.flag cmd "singleBatch") ~no_timeout:(Fields.flag cmd "noCursorTimeout") ~docs source
  in
  match found with
  | None ->
    let sort = Hint.order hint sort in
    ignore (Observer.query ~vars (Backend.query ~selector:filter ~sort ~fields ()));
    no_texts ask name filter;
    first (Derived.find ask ~vars name ~sort ?skip ?limit ~fields filter)
  | Some (e, c) when Staged.is_made ask c ->
    let natural = if Hint.is_natural sort then Some sort else None in
    let source = Staged.make ask (e, c) ~vars ?hint ?sort:natural (Aggregate.of_find ~sort ?skip ?limit ~fields filter) in
    first (Staged.cursor ask e source)
  | Some (e, c) ->
    let tx = Ask.tx ask in
    if Fields.flag cmd "tailable" then
      (* as they lie, whatever index there is *)
      let from = Engine.cursor e ~vars ~sort:(Bson.doc [ ("$natural", Int 1) ]) ?skip ?limit ~fields ~tail:true c filter in
      let next ~pace ~effort ~docs = Engine.next_encoded ~pace ~effort from ~docs ~bytes:Batches.most_bytes in
      let again = if Fields.flag cmd "awaitData" then Some (fun ~seconds look -> Engine.await e ~of_:c ~seconds look) else None in
      first (Tail { next; at_end = (fun () -> Engine.at_end from); again })
    else
      let from = Engine.cursor e ?hint:(Hint.name ?tx c hint) ?min ?max ~vars ~sort:(Hint.order hint sort) ?skip ?limit ~fields c (Hint.within ?tx c hint filter) in
      first (Cursors.found from ~limit filter)

(* ---- count and distinct --------------------------------------------------------------------------------- *)

let count_fields = shared @ Fields.[ ("query", Object); ("skip", Count); ("limit", Any); ("fields", Any) ]

(* a negative one means the same *)
let count_limit cmd =
  match Bson.get cmd "limit" with
  | None -> 0
  | Some (Int64 n) when n = Int64.min_int -> Refused.refuse 2 "limit value for count cannot be min long"
  | Some v -> ( match Fields.exact "limit" v with Some n -> abs n | None -> Refused.refuse 2 "limit value is not a valid number")

(* of a command that gives no cursor *)
let over_documents (ask : Ask.t) ~vars query f =
  let understood () = ignore (Matcher.compile ~vars query) in
  Batches.during (Batches.command ask.name (Ask.namespace ask (Ask.collection ask))) ~understood f

let counting query ~skip ~limit = Aggregate.of_find ~skip ~limit query @ [ Bson.doc [ ("$count", Bson.str "n") ] ]
let counted = function doc :: _ -> Option.value ~default:0 (Bson.get_int doc "n") | [] -> 0

let all_of (ask : Ask.t) =
  let cmd = ask.cmd in
  let query = Fields.object_ cmd "query" and hint = Bson.get cmd "hint" in
  Hint.check hint;
  let skip = Option.value ~default:0 (Fields.number cmd "skip") and limit = count_limit cmd and name = Ask.collection ask in
  let found = Ask.existing ask name in
  let vars = Ask.vars ask ?of_:found cmd in
  match found with
  | None -> ignore (Matcher.compile ~vars query); counted (Derived.all ask ~vars name (counting query ~skip ~limit))
  | Some (e, c) when Staged.is_made ask c -> counted (Staged.results ask e (Staged.make ask (e, c) ~vars ?hint (counting query ~skip ~limit)))
  | Some (e, c) ->
    let tx = Ask.tx ask in
    let selector = Hint.within ?tx c hint query and hint = Hint.name ?tx c hint in
    let most = if limit > 0 then Some (Num.sum skip limit) else None in
    max 0 (over_documents ask ~vars selector (fun () -> Engine.count e ?tx ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ?hint ?most ~vars c selector) - skip)

let count ask = Answer.values [ ("n", Int (all_of ask)) ]

let distinct_fields = shared @ Fields.[ ("key", Text); ("query", Object) ]

let different_values (ask : Ask.t) =
  let cmd = ask.cmd in
  let key = Option.get (Fields.text cmd "key") and query = Fields.object_ cmd "query" and hint = Bson.get cmd "hint" in
  if String.contains key '\000' then Refused.refuse 9527900 "Key field cannot contain an embedded null byte";
  ignore (Path.names ~most:max_int key);
  Hint.check hint;
  let name = Ask.collection ask in
  let found = Ask.existing ask name in
  let vars = Ask.vars ask ?of_:found cmd in
  match found with
  | None ->
    ignore (Matcher.compile ~vars query);
    no_texts ask name query;
    Distinct.values ?collation:vars.collation (Distinct.path key) (List.to_seq (Derived.all ask ~vars name (Aggregate.of_find query)))
  | Some (e, c) when Staged.is_made ask c ->
    no_texts ask name query;
    let there = List.to_seq (Staged.results ask e (Staged.make ask (e, c) ~vars ?hint (Aggregate.of_find query))) in
    Distinct.values ?collation:vars.collation (Distinct.path key) there
  | Some (e, c) ->
    let tx = Ask.tx ask in
    let query = Hint.within ?tx c hint query and hint = Hint.name ?tx c hint in
    over_documents ask ~vars query (fun () -> Engine.distinct e ?tx ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ?hint ~vars c key query)

let distinct ask =
  let answer = [ ("values", Bson.Array (different_values ask)) ] in
  if String.length (Codec.encode (Bson.doc answer)) > Batches.most_bytes then Refused.refuse 17217 "distinct too big, 16mb cap";
  Answer.values (answer @ Ask.as_of ask)
