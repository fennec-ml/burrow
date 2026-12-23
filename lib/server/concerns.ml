open Burrow
open Query

(* ---- of a read --------------------------------------------------------------------------------------------- *)

type levels = Only_local | All_but_snapshot | All

let known = [ "local"; "available"; "majority"; "linearizable"; "snapshot" ]

let unsupported name level why =
  Refused.refuse 72 "Command %s does not support { readConcern: { level: \"%s\", provenance: \"clientSupplied\" } } :: caused by :: %s" name level why

let is_of_snapshot cmd = Fields.text (Fields.object_ cmd "readConcern") "level" = Some "snapshot"

let time_of cmd =
  match Bson.get (Fields.object_ cmd "readConcern") "atClusterTime" with
  | None -> None
  | Some (Timestamp { t; i }) -> Some (t, i)
  | Some v -> Refused.refuse 14 "\"atClusterTime\" had the wrong type. Expected 17, found %s" (Schema.type_name v)

let check_time cmd ~in_transaction =
  let there = Fields.there (Fields.object_ cmd "readConcern") in
  if time_of cmd <> None then begin
    if there "afterClusterTime" then
      Refused.refuse 72
        "Specifying a timestamp for readConcern snapshot in a causally consistent session is not allowed. See https://docs.mongodb.com/manual/core/read-isolation-consistency-recency/#causal-consistency";
    if not (is_of_snapshot cmd) then Refused.refuse 72 "atClusterTime field can be set only if level is equal to snapshot";
    if in_transaction then Refused.refuse 72 "a transaction of Burrow begins with what is there now, and not with what was at an atClusterTime"
  end

(* There is one server, and what is read from it was committed: the levels do not differ, but for one. *)
let check_read (server : Server.t) cmd ~name ~levels ~in_transaction =
  let concern = Fields.object_ cmd "readConcern" in
  check_time cmd ~in_transaction;
  match Fields.text concern "level" with
  | None | Some "local" -> ()
  | Some level when not (List.mem level known) -> Refused.refuse 2 "Enumeration value '%s' for field 'readConcern.level' is not a valid value." level
  | Some ("available" | "linearizable") when in_transaction ->
    Refused.refuse 72 "The readConcern level must be either 'local' (default), 'majority' or 'snapshot' in order to run in a transaction"
  | Some _ when in_transaction -> ()
  | Some level when levels = Only_local -> unsupported name level "read concern not supported"
  | Some ("snapshot" as level) when levels = All_but_snapshot -> unsupported name level "read concern snapshot not supported"
  | Some ("linearizable" | "snapshot") when server.replica_set = None -> Refused.refuse 123 "node needs to be a replica set member to use read concern"
  | Some _ -> ()

(* ---- of a write ----------------------------------------------------------------------------------------------- *)

type write = { w : Bson.t option; wtimeout : int; durable : bool }

let write_fields = Fields.(make [ ("w", Any); ("j", Truth); ("fsync", Truth); ("wtimeout", Any); ("provenance", Text) ])

let check_w (server : Server.t) (w : Bson.t) =
  let alone = server.replica_set = None in
  match (w, Bson.as_float w) with
  | _, Some n when Float.is_nan n -> Refused.refuse 9 "w cannot be NaN"
  | Document [], _ -> Refused.refuse 9 "tagged write concern requires tags"
  | String s, _ when String.contains s '\000' -> Refused.refuse 9 "w has illegal embedded NUL byte, w: %s" s
  | _, Some n when n < 0. || n > 50. -> Refused.refuse 9 "w has to be a non-negative number and not greater than 50; found: %s" (Shown.value w)
  | _, Some n when n > 1. && alone -> Refused.refuse 2 "cannot use 'w' > 1 when a host is not replicated"
  | _, Some _ | String "majority", _ -> ()
  | Document tags, _ when List.exists (fun (_, v) -> not (Fields.is_number v)) tags ->
    let name, v = List.find (fun (_, v) -> not (Fields.is_number v)) tags in
    Refused.refuse 9 "tags must be a single level document with only number values; found: %s: %s" name (Shown.value v)
  | (String _ | Document _), _ when not alone -> ()
  | (String _ | Document _), _ -> Refused.refuse 2 "cannot use non-majority 'w' mode %s when a host is not a member of a replica set" (Shown.value w)
  | _ -> Refused.refuse 9 "w has to be a number, string, or object; found: %s" (Schema.type_name w)

let of_write server cmd =
  match Fields.object_opt cmd "writeConcern" with
  | None -> None
  | Some d ->
    Fields.check_all write_fields "WriteConcernOptions" d;
    let j = Fields.flag d "j" and w = match Bson.get d "w" with Some Null -> None | w -> w in
    if j && Fields.flag d "fsync" then Refused.refuse 9 "fsync and j options cannot be used together";
    Option.iter (check_w server) w;
    Some { w; wtimeout = Option.value ~default:0 (Option.bind (Bson.get d "wtimeout") Fields.whole); durable = j || Fields.flag d "fsync" || w = Some (String "majority") }

(* What needs members that there are not is written all the same, and the client is told. *)
let unsatisfied t =
  match t.w with
  | Some (String "majority") | None -> None
  | Some (String mode) -> Some (79, Printf.sprintf "No write concern mode named '%s' found in replica set configuration" mode)
  | Some (Document ((tag, _) :: _)) -> Some (4, Printf.sprintf "No replica set tag key %s in config" tag)
  | Some w -> if Option.value ~default:0. (Bson.as_float w) > 1. then Some (100, "Not enough data-bearing nodes") else None

let satisfy t server dbs =
  let sync db = Option.iter Engine.sync (Server.find server db) in
  if t.durable then if dbs = [] then Server.each_database server Engine.sync else List.iter sync dbs;
  match (unsatisfied t, t.w) with
  | Some (code, why), Some w ->
    let asked = Bson.doc [ ("w", w); ("wtimeout", Int t.wtimeout); ("provenance", String "clientSupplied") ] in
    [ ("writeConcernError",
       Bson.doc [ ("code", Int code); ("codeName", String (Codes.name code)); ("errmsg", String why); ("errInfo", Bson.doc [ ("writeConcern", asked) ]) ]) ]
  | _ -> []
