open Burrow
open Query

let shared = Fields.[ ("hint", Any); ("collation", Object); ("maxTimeMS", Any) ]

(* ---- find ------------------------------------------------------------------------------------------ *)

let find_fields =
  shared
  @ Fields.[ ("skip", Count); ("limit", Count); ("batchSize", Count); ("let", Object) ]
  @ Fields.(not_null
      [ ("filter", Object); ("projection", Object); ("sort", Object); ("collation", Object); ("singleBatch", Flag); ("min", Object); ("max", Object);
        ("returnKey", Flag); ("showRecordId", Flag); ("tailable", Flag); ("awaitData", Flag); ("noCursorTimeout", Flag); ("allowPartialResults", Flag);
        ("allowDiskUse", Flag); ("oplogReplay", Flag); ("mirrored", Flag) ])

let refuse_what_there_is_not cmd =
  let set (name, v) =
    match (name, v) with
    | ("returnKey" | "showRecordId"), _ when Expr.truthy v -> Ask.refuse_option name
    | ("min" | "max"), Bson.Document (_ :: _) -> Ask.refuse_option name
    | "awaitData", _ when Expr.truthy v && not (Fields.flag cmd "tailable") -> Refused.refuse 9 "Cannot set 'awaitData' without also setting 'tailable'"
    | "tailable", _ when Expr.truthy v -> Refused.refuse 2 "error processing query: tailable cursor requested on non capped collection"
    | _ -> ()
  in
  List.iter set (Bson.fields cmd)

let find (ask : Ask.t) =
  let cmd = ask.cmd in
  let name = Ask.collection ask in
  let ns = Ask.namespace ask name and hint = Bson.get cmd "hint" in
  refuse_what_there_is_not cmd;
  Ask.collation cmd;
  Hint.check hint;
  let found = Ask.existing ask name and vars = Ask.vars ask cmd in
  let sort = Hint.order ?tx:(Ask.tx ask) (Option.map snd found) hint (Fields.object_ cmd "sort") in
  let filter = Fields.object_ cmd "filter" and fields = Fields.object_ cmd "projection" in
  match found with
  | None ->
    ignore (Observer.query ?vars (Backend.query ~selector:filter ~sort ~fields ()));
    Batches.none ns
  | Some (e, c) ->
    let cursor = Engine.cursor e ?vars ~sort ?skip:(Fields.number cmd "skip") ?limit:(Fields.number cmd "limit") ~fields c (Hint.within ?tx:(Ask.tx ask) c hint filter) in
    let docs = Option.value ~default:Batches.usual (Fields.number cmd "batchSize") in
    Batches.first ask ~ns ~only:(Fields.flag cmd "singleBatch") ~no_timeout:(Fields.flag cmd "noCursorTimeout") ~docs (Found cursor)

(* ---- count and distinct --------------------------------------------------------------------------------- *)

let count_fields = shared @ Fields.[ ("query", Object); ("skip", Count); ("limit", Any); ("fields", Any) ]

(* a negative one means the same *)
let count_limit cmd =
  match Bson.get cmd "limit" with
  | None -> 0
  | Some (Int64 n) when n = Int64.min_int -> Refused.refuse 2 "limit value for count cannot be min long"
  | Some v -> ( match Fields.exact "limit" v with Some n -> abs n | None -> Refused.refuse 2 "limit value is not a valid number")

(* one that ends early reads no further *)
let count_within ask e c selector ~skip ~limit =
  let cursor = Engine.cursor e ~skip ~limit ~fields:(Bson.doc [ ("_id", Int 1) ]) c selector in
  let rec go n =
    if Engine.at_end cursor then n else go (n + List.length (Engine.next_encoded ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) cursor ~docs:1000 ~bytes:max_int))
  in
  go 0

let count (ask : Ask.t) =
  let cmd = ask.cmd in
  let query = Fields.object_ cmd "query" and hint = Bson.get cmd "hint" in
  Ask.collation cmd;
  Hint.check hint;
  let skip = Option.value ~default:0 (Fields.number cmd "skip") and limit = count_limit cmd in
  let n =
    match Ask.existing ask (Ask.collection ask) with
    | None -> ignore (Matcher.compile query); 0
    | Some (e, c) ->
      let selector = Hint.within ?tx:(Ask.tx ask) c hint query in
      if limit > 0 && selector <> Document [] then count_within ask e c selector ~skip ~limit
      else
        let all = max 0 (Engine.count e ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) c selector - skip) in
        if limit > 0 then min all limit else all
  in
  Answer.values [ ("n", Int n) ]

let distinct_fields = shared @ Fields.[ ("key", Text); ("query", Object) ]

let distinct (ask : Ask.t) =
  let cmd = ask.cmd in
  let key = Option.get (Fields.text cmd "key") and query = Fields.object_ cmd "query" and hint = Bson.get cmd "hint" in
  if String.contains key '\000' then Refused.refuse 9527900 "Key field cannot contain an embedded null byte";
  ignore (Path.names key);
  Ask.collation cmd;
  Hint.check hint;
  let values =
    match Ask.existing ask (Ask.collection ask) with
    | None -> ignore (Matcher.compile query); []
    | Some (e, c) -> Engine.distinct e ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) c key (Hint.within ?tx:(Ask.tx ask) c hint query)
  in
  let answer = [ ("values", Bson.Array values) ] in
  if String.length (Codec.encode (Bson.doc answer)) > Batches.most_bytes then Refused.refuse 17217 "distinct too big, 16mb cap";
  Answer.values answer
