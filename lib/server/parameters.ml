open Query

type kind = Truth | Whole of int (* and at least this *)
type change = Never | At_start | Always
type t = { name : string; kind : kind; change : change; get : Server.t -> Bson.t; set : Server.t -> int -> unit }

let fixed name v = { name; kind = Truth; change = Never; get = (fun _ -> v); set = (fun _ _ -> ()) }
let tuned (server : Server.t) = server.tuning
let whole ?(least = 0) name get set = { name; kind = Whole least; change = Always; get = (fun s -> Bson.Int (get (tuned s))); set = (fun s n -> set (tuned s) n) }
let truth name get set = { name; kind = Truth; change = Always; get = (fun s -> Bson.Bool (get (tuned s))); set = (fun s n -> set (tuned s) (n <> 0)) }

(* what Burrow does not do otherwise *)
let always name v why = { (fixed name (Bson.Bool v)) with change = Always; set = (fun _ n -> if n <> 0 <> v then Refused.refuse 72 "%s" why) }

let all : t list =
  [ whole "logLevel" (fun t -> t.log_level) (fun t n -> t.log_level <- n);
    truth "quiet" (fun t -> t.quiet) (fun t b -> t.quiet <- b);
    whole "transactionLifetimeLimitSeconds" ~least:1 (fun t -> t.transaction_seconds) (fun t n -> t.transaction_seconds <- n);
    whole "maxTransactionLockRequestTimeoutMillis" (fun t -> t.lock_ms) (fun t n -> t.lock_ms <- n);
    whole "cursorTimeoutMillis" (fun t -> t.cursor_ms) (fun t n -> t.cursor_ms <- n);
    whole "ttlMonitorSleepSecs" ~least:1 (fun t -> t.expire_seconds) (fun t n -> t.expire_seconds <- n);
    always "ttlMonitorEnabled" true "Burrow always removes what has expired";
    always "notablescan" false "Burrow does not refuse queries for which there is no index";
    whole "scramIterationCount" ~least:5000 (fun t -> t.sha1_rounds) (fun t n -> t.sha1_rounds <- n);
    whole "scramSHA256IterationCount" ~least:5000 (fun t -> t.sha256_rounds) (fun t n -> t.sha256_rounds <- n);
    { (truth "enableLocalhostAuthBypass" (fun t -> t.localhost_exception) (fun t b -> t.localhost_exception <- b)) with change = At_start };
    truth "requireApiVersion" (fun t -> t.needs_version) (fun t b -> t.needs_version <- b);
    whole "maxCommandMemoryBytes" ~least:1_000_000 (fun t -> t.command_memory) (fun t n -> t.command_memory <- n);
    fixed "authenticationMechanisms" (Array [ String "SCRAM-SHA-1"; String "SCRAM-SHA-256" ]);
    fixed "authSchemaVersion" (Int 5);
    fixed "featureCompatibilityVersion" (Bson.doc [ ("version", String Status.compatibility) ]);
    fixed "maxBSONDepth" (Int 200);
    fixed "localLogicalSessionTimeoutMinutes" (Int (int_of_float Session.lifetime / 60));
    fixed "logicalSessionRefreshMillis" (Int 300_000);
    { (fixed "enableTestCommands" Null) with get = (fun s -> Bool (s.failing <> None)) };
    { (fixed "readOnly" Null) with get = (fun s -> Bool s.read_only) } ]

let find name = List.find_opt (fun p -> p.name = name) all

(* ---- asking ------------------------------------------------------------------------------------------ *)

let own = [ "comment"; "$db"; "lsid"; "$clusterTime"; "$readPreference"; "maxTimeMS"; "apiVersion"; "apiStrict"; "apiDeprecationErrors" ]
let named (ask : Ask.t) = List.filter (fun (name, _) -> name <> ask.name && not (List.mem name own)) (Bson.fields ask.cmd)

let get (ask : Ask.t) =
  let details, everything =
    match Bson.get ask.cmd ask.name with
    | Some (String "*") -> (false, true)
    | Some (Document _ as d) -> (Fields.flag d "showDetails", Fields.flag d "allParameters")
    | _ -> (false, Fields.flag ask.cmd "allParameters")
  in
  let wanted = named ask in
  let shown p =
    let v = p.get ask.server in
    if details then Bson.doc [ ("value", v); ("settableAtRuntime", Bool (p.change = Always)); ("settableAtStartup", Bool (p.change <> Never)) ] else v
  in
  match List.filter (fun p -> everything || List.mem_assoc p.name wanted) all with
  | [] -> Refused.refuse 72 "no option found to get"
  | found -> Answer.values (List.map (fun p -> (p.name, shown p)) found)

(* ---- changing ------------------------------------------------------------------------------------------ *)

let coerced p (v : Bson.t) =
  let no why = Refused.refuse 2 "Failed validating %s: %s" p.name why in
  match (v, Bson.as_float v) with
  | Bool b, _ -> Bool.to_int b
  | _, None -> no "Unable to coerce value to integral type"
  | _, Some f when not (Float.is_finite f) -> no "Unable to coerce NaN/Inf to integral type"
  | _, Some f when Float.abs f > 0x1p63 -> no "Out of bounds coercing to integral value"
  | _ -> Option.get (Fields.whole v)

let change server p n =
  (match p.kind with
   | Whole least when n < least -> Refused.refuse 2 "Invalid value for parameter %s: %d is not greater than or equal to %d" p.name n least
   | _ -> ());
  p.set server n;
  Eio.Condition.broadcast server.tuning.changed

let set (ask : Ask.t) =
  let one (name, v) =
    match find name with
    | None -> Refused.refuse 72 "attempted to set unrecognized parameter [%s], use help:true to see options " name
    | Some { change = Never | At_start; _ } -> Refused.refuse 20 "not allowed to change [%s] at runtime" name
    | Some p -> let was = p.get ask.server in change ask.server p (coerced p v); was
  in
  match List.map one (named ask) with
  | [] -> Refused.refuse 72 "no option found to set, use help:true to see options "
  | was :: _ -> Answer.values [ ("was", was) ]

let start server name text =
  match find name with
  | None -> false
  | Some { change = Never; _ } -> Refused.refuse 2 "Cannot use --setParameter to set '%s' at startup" name
  | Some p ->
    let n =
      match (p.kind, String.lowercase_ascii text, int_of_string_opt text) with
      | Truth, "true", _ -> 1
      | Truth, "false", _ -> 0
      | _, _, Some n -> n
      | _, _, None -> Refused.refuse 2 "Bad value for parameter \"%s\": Did not consume whole string." name
    in
    change server p n;
    true
