open Burrow
open Query

let validate_fields = Fields.[ ("full", Truth); ("repair", Truth); ("metadata", Truth); ("checkBSONConformance", Truth); ("fixMultikey", Truth); ("background", Truth) ]

(* Every document is read. That the indexes agree with them is not looked at. *)
let validate (ask : Ask.t) =
  let name = Ask.collection ask in
  match Ask.existing ask name with
  | None -> Refused.refuse 26 "Collection '%s' does not exist to validate." (Ask.namespace ask name)
  | Some (e, c) ->
    let cursor = Engine.cursor e c (Document []) in
    let rec read n = if Engine.at_end cursor then n else read (n + List.length (Engine.next ~pace:(Ask.pace ask) cursor 100)) in
    let n, errors = match read 0 with n -> (n, []) | exception Codec.Malformed why -> (0, [ Bson.str why ]) in
    Answer.values
      [ ("valid", Bool (errors = [])); ("repaired", Bool false); ("ns", String (Ask.namespace ask name)); ("warnings", Array []); ("errors", Array errors);
        ("nrecords", Int n); ("nIndexes", Int (Indexes.number c)) ]

(* The file has no holes to close: what is freed is written to again. *)
let compact_fields = Fields.[ ("force", Flag); ("freeSpaceTargetMB", Number); ("dryRun", Flag) ]
let compact ask = ignore (Ask.there ask (Ask.collection ask)); Answer.values [ ("bytesFreed", Int64 0L) ]

let sync_fields = Fields.[ ("lock", Truth); ("async", Truth) ]

let sync (ask : Ask.t) =
  if Fields.flag ask.cmd "lock" then Ask.refuse_option "lock";
  Server.each_database ask.server Engine.sync;
  Answer.values [ ("numFiles", Int 1) ]

let plan_fields = Fields.[ ("query", Object); ("projection", Object); ("sort", Object) ]
