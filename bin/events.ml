open Bson

let error e = match e with Query.Refused.Refused (_, why) -> why | e -> Printexc.to_string e

(* ---- a command, but not all of a large one ---------------------------------------------------------------- *)

let longest_text = 200
let most_values = 200

let cut s =
  let rec boundary at = if at > 0 && Char.code s.[at] land 0xC0 = 0x80 then boundary (at - 1) else at in
  if String.length s <= longest_text then s else String.sub s 0 (boundary longest_text) ^ "..."

let brief command =
  let left = ref most_values in
  let rec some one rest = function
    | [] -> []
    | items when !left <= 0 -> [ rest (Printf.sprintf "%d more" (List.length items)) ]
    | item :: items -> decr left; let item = one item in item :: some one rest items
  in
  let rec value = function
    | Document fields -> Document (some (fun (name, v) -> (name, value v)) (fun more -> ("...", String more)) fields)
    | Array items -> Array (some value (fun more -> String more) items)
    | String s -> String (cut s)
    | Binary { data; _ } when String.length data > longest_text -> String (Printf.sprintf "%d bytes" (String.length data))
    | v -> v
  in
  value command

let namespace db = function Document ((_, String name) :: _) -> db ^ "." ^ name | _ -> db

(* ---- lines -------------------------------------------------------------------------------------------------------- *)

let who (e : Burrow_server.Event.t) =
  let user = match Option.map (fun u -> (u, String.rindex_opt u '@')) e.user with
    | Some (u, Some at) -> [ ("user", String (String.sub u 0 at)); ("db", String (String.sub u (at + 1) (String.length u - at - 1))) ]
    | Some (u, None) -> [ ("user", String u) ]
    | None -> []
  in
  ("client", String e.peer) :: user

let log log (e : Burrow_server.Event.t) =
  let context = if e.connection = 0 then "listener" else Printf.sprintf "conn%d" e.connection in
  let say ?severity component id message fields = Log.say log ?severity component id ~context message fields in
  let remote = [ ("remote", String e.peer); ("connectionId", Int e.connection) ] in
  match e.what with
  | Came -> say "NETWORK" 22943 "Connection accepted" remote
  | Went -> say "NETWORK" 22944 "Connection ended" remote
  | Turned_away -> say "NETWORK" 22942 "Connection refused because there are too many open connections" [ ("remote", String e.peer) ]
  | Says program -> say "NETWORK" 51800 "client metadata" (remote @ [ ("client", String context); ("doc", program) ])
  | Logged_in -> say "ACCESS" 5286306 "Successfully authenticated" (who e @ [ ("result", Int 0) ])
  | Login_failed -> say "ACCESS" 5286307 "Failed to authenticate" (who e @ [ ("result", Int 18) ])
  | Denied { command; db } ->
    let why = Printf.sprintf "not authorized on %s to execute command %s" db command in
    let error = Document [ ("code", Int 13); ("codeName", String "Unauthorized"); ("errmsg", String why) ] in
    say "ACCESS" 20436 "Checking authorization failed" (who e @ [ ("error", error) ])
  | Slow { db; seconds; asked; origin; plan; keys; documents; returned; error; _ } ->
    let given name f = Option.fold ~none:[] ~some:(fun v -> [ (name, f v) ]) in
    let examined plan = [ ("planSummary", String plan); ("keysExamined", Int keys); ("docsExamined", Int documents) ] in
    let failure (code, why) = [ ("ok", Int 0); ("errMsg", String why); ("errName", String (Burrow_server.error_name code)); ("errCode", Int code) ] in
    say "COMMAND" 51803 "Slow query"
      ([ ("type", String "command"); ("ns", String (namespace db asked)); ("command", brief asked) ]
      @ given "originatingCommand" brief origin @ Option.fold ~none:[] ~some:examined plan
      @ given "nreturned" (fun n -> Int n) returned @ Option.fold ~none:[] ~some:failure error
      @ [ ("remote", String e.peer); ("durationMillis", Int (int_of_float (seconds *. 1000.))) ])
  | Unfit { ns; document; why; taken } ->
    say ~severity:Warning "STORAGE" (if taken then 20294 else 7488700) (if taken then "Document would fail validation" else "Document failed validation")
      [ ("namespace", String ns); ("document", brief document); ("errInfo", why) ]
  | Failed { command; db; error = e } ->
    say ~severity:Error "COMMAND" 5 "A command went wrong, which is a mistake in Burrow"
      [ ("command", String command); ("db", String db); ("error", String (error e)) ]
  | Configured { first; configuration } ->
    let id, command = if first then (21356, "replSetInitiate") else (21352, "replSetReconfig") in
    say "REPL" id (command ^ " admin command received from client") [];
    Replication.in_use log ~context ~first configuration
  | Broken e -> say "NETWORK" 6 "A connection broke" (("error", String (error e)) :: remote)
  | Unusable { why; _ } -> Log.say log ~severity:Warning ~startup:true "STORAGE" 8 ~context:"initandlisten" (String.capitalize_ascii why) []
