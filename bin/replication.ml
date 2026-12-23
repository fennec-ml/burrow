open Bson

(* Programs that start a mongod wait for some of these lines. *)

let none log =
  let why = "Did not find replica set configuration document in local.system.replset" in
  let error = [ ("code", Int 47); ("codeName", String "NoMatchingDocument"); ("errmsg", String why) ] in
  Log.say log "REPL" 21313 ~context:"initandlisten" "Did not find local replica set configuration document at startup" [ ("error", Document error) ]

(* It has nobody to ask, and is the first among one at once. *)
let became_primary log ~context =
  let say component id = Log.say log component id ~context in
  let step (before, now) = say "REPL" 21358 "Replica set state transition" [ ("newState", String now); ("oldState", String before) ] in
  List.iter step [ ("STARTUP", "STARTUP2"); ("STARTUP2", "RECOVERING"); ("RECOVERING", "SECONDARY") ];
  say "ELECTION" 21450 "Election succeeded, assuming primary role" [ ("term", Int 1) ];
  step ("SECONDARY", "PRIMARY");
  say "REPL" 21331 "Transition to primary complete; database writes are now permitted" [ ("term", Int 1) ]

let in_use log ~context ~first configuration =
  Log.say log "REPL" 21392 ~context "New replica set config in use" [ ("config", configuration) ];
  if first then became_primary log ~context
