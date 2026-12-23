open Burrow
open Query

(* ---- of a read --------------------------------------------------------------------------------------------- *)

type levels = Only_local | All_but_snapshot | All

let known = [ "local"; "available"; "majority"; "linearizable"; "snapshot" ]

let unsupported name level why =
  Refused.refuse 72 "Command %s does not support { readConcern: { level: \"%s\", provenance: \"clientSupplied\" } } :: caused by :: %s" name level why

let is_of_snapshot cmd = Fields.text (Fields.object_ cmd "readConcern") "level" = Some "snapshot"

let time said name = match Bson.get said name with Some (Timestamp { t; i }) -> Some (Clock.make t i) | _ -> None
let time_of cmd = time (Fields.object_ cmd "readConcern") "atClusterTime"
let after cmd = time (Fields.object_ cmd "readConcern") "afterClusterTime"

(* It may have heard of a later time than this server, and says so. *)
let check_after cmd after =
  (match Fields.text (Fields.object_ cmd "readConcern") "level" with
   | None | Some ("local" | "majority" | "snapshot") -> ()
   | Some _ -> Refused.refuse 72 "afterClusterTime field can be set only if level is equal to majority, local, or snapshot");
  let heard = Option.value ~default:Clock.none (time (Fields.object_ cmd "$clusterTime") "clusterTime") in
  Snapshots.check_time "afterClusterTime" after ~now:(max heard (Clock.now ()))

let check_time cmd ~in_transaction =
  Option.iter (check_after cmd) (after cmd);
  if time_of cmd <> None then begin
    if after cmd <> None then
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

(* What a client has heard of is to be there for it, also if it is just being written. *)
let catch_up (server : Server.t) cmd ~db =
  Option.iter (fun after -> Option.iter (fun e -> Engine.settle e (min after (Clock.now ()))) (Server.find server db)) (after cmd)

(* ---- of a write ----------------------------------------------------------------------------------------------- *)

let of_write (server : Server.t) cmd =
  match Fields.object_opt cmd "writeConcern" with
  | Some d -> Some (Write_concern.read ~alone:(server.replica_set = None) d)
  | None -> Defaults.write server.defaults

(* With [Full] each write has waited already, and what is not to be on a disk is not waited for. *)
let wait e = if Engine.durability e = Relaxed then Engine.sync e

let satisfy (t : Write_concern.t) (server : Server.t) dbs =
  if t.durable then List.iter wait (if dbs = [] then List.map snd (Databases.opened server.databases) else List.filter_map (Server.find server) dbs);
  match (Write_concern.unsatisfied t, t.w) with
  | Some (code, why), Some w ->
    let asked = Bson.doc [ ("w", w); ("wtimeout", Int t.wtimeout); ("provenance", String "clientSupplied") ] in
    [ ("writeConcernError",
       Bson.doc [ ("code", Int code); ("codeName", String (Codes.name code)); ("errmsg", String why); ("errInfo", Bson.doc [ ("writeConcern", asked) ]) ]) ]
  | _ -> []
