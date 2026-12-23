(* The connection was lost, or this server cannot write just now: the same command may succeed a moment later. *)
let passing = [ 6; 7; 89; 91; 134; 189; 262; 317; 358; 384; 412; 462; 9001; 10107; 11600; 11602; 13435; 13436 ]

(* Of a transaction nothing is left after these, and it may succeed from its start on. *)
let undone = [ 24; 112; 150; 246; 251; 267 ]

let stream_ends = [ 280; 286 ]
let again = "RetryableWriteError"

let of_error cmd code =
  let numbered = Fields.there cmd "txnNumber" and in_transaction = Fields.there cmd "autocommit" in
  let ends = match cmd with Bson.Document ((("commitTransaction" | "abortTransaction"), _) :: _) -> true | _ -> false in
  if List.mem code stream_ends then [ "NonResumableChangeStreamError" ]
  else if not numbered then []
  else if List.mem code passing then [ (if in_transaction && not ends then "TransientTransactionError" else again) ]
  else if in_transaction && List.mem code undone then [ "TransientTransactionError" ]
  else []

let of_write_concern cmd code = if Fields.there cmd "txnNumber" && List.mem code passing then [ again ] else []
