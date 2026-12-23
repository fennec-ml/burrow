(* The connection was lost, or this server cannot write just now: the same command may succeed a moment later. *)
let passing = [ 6; 7; 89; 91; 134; 189; 262; 317; 358; 384; 412; 462; 9001; 10107; 11600; 11602; 13435; 13436 ]

(* Of a transaction nothing is left after these, and it may succeed from its start on. *)
let undone = [ 24; 112; 150; 246; 251; 267 ]

(* What a change stream has to say then is not there any more. *)
let lost = [ 280; 286 ]

let overloaded = 462

let again = "RetryableWriteError"

let of_stream code =
  if List.mem code lost then [ "NonResumableChangeStreamError" ]
  else if List.mem code (133 :: 150 :: 175 :: 234 :: passing) then [ "ResumableChangeStreamError" ]
  else []

let begins_stream cmd = match Fields.list cmd "pipeline" with Document (("$changeStream", _) :: _) :: _ -> true | _ -> false
let ends = function Bson.Document ((("commitTransaction" | "abortTransaction"), _) :: _) -> true | _ -> false

(* A statement of a transaction is not sent again alone, but its end can be. *)
let can_come_again cmd code = Fields.there cmd "txnNumber" && List.mem code passing && (ends cmd || not (Fields.there cmd "autocommit"))

let of_command cmd code =
  if begins_stream cmd then of_stream code
  else if can_come_again cmd code then [ again ]
  else if Fields.there cmd "autocommit" && List.mem code (undone @ passing) then [ "TransientTransactionError" ]
  else []

let of_error cmd code = of_command cmd code @ if code = overloaded then [ "SystemOverloadedError" ] else []
let of_write_concern cmd code = if can_come_again cmd code then [ again ] else []
