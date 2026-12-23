open Burrow
open Query

(* ---- of a read --------------------------------------------------------------------------------------------- *)

let levels = [ "local"; "available"; "majority"; "linearizable"; "snapshot" ]

(* There is one server, and what is read from it was committed: the levels do not differ. *)
let check_read (server : Server.t) cmd ~name ~reads ~in_transaction =
  let concern = Fields.object_ cmd "readConcern" in
  match Fields.text concern "level" with
  | None | Some "local" -> ()
  | Some level when not (List.mem level levels) -> Refused.refuse 2 "Enumeration value '%s' for field 'readConcern.level' is not a valid value." level
  | Some ("available" | "linearizable") when in_transaction ->
    Refused.refuse 72 "The readConcern level must be either 'local' (default), 'majority' or 'snapshot' in order to run in a transaction"
  | Some _ when in_transaction -> ()
  | Some level when not reads ->
    Refused.refuse 72 "Command %s does not support { readConcern: { level: \"%s\", provenance: \"clientSupplied\" } } :: caused by :: read concern not supported" name level
  | Some ("linearizable" | "snapshot") when server.replica_set = None -> Refused.refuse 123 "node needs to be a replica set member to use read concern"
  | Some "snapshot" -> Refused.refuse 72 "Burrow reads from a snapshot in transactions only"
  | Some _ -> ()

(* ---- of a write ----------------------------------------------------------------------------------------------- *)

let of_write (server : Server.t) cmd =
  match Fields.object_opt cmd "writeConcern" with
  | Some d -> Some (Write_concern.read ~alone:(server.replica_set = None) d)
  | None -> Defaults.write server.defaults

(* With [Full] each write has waited already, and what is not to be on a disk is not waited for. *)
let wait e = if Engine.durability e = Relaxed then Engine.sync e

let satisfy (t : Write_concern.t) server dbs : Answer.t =
  if t.durable then if dbs = [] then Server.each_database server wait else List.iter (fun db -> Option.iter wait (Server.find server db)) dbs;
  match (Write_concern.unsatisfied t, t.w) with
  | Some (code, why), Some w ->
    let asked = Bson.doc [ ("w", w); ("wtimeout", Int t.wtimeout); ("provenance", String "clientSupplied") ] in
    Answer.values
      [ ("writeConcernError",
         Bson.doc [ ("code", Int code); ("codeName", String (Codes.name code)); ("errmsg", String why); ("errInfo", Bson.doc [ ("writeConcern", asked) ]) ]) ]
  | _ -> []
