type endpoint = {
  server : Commands.server;
  logins : (string, Scram.credential * Role.t list) Hashtbl.t;
  secret : string;
  slow_ms : int option;
  heard : Event.t -> unit;
  open_ : int Atomic.t;
}

type t = { endpoint : endpoint; peer : string; number : int; mutable login : (string * Role.t list) option; mutable trying : (string * Scram.t) option }

let numbers = Atomic.make 1
let tell t ?user what = t.endpoint.heard { at = Unix.gettimeofday (); peer = t.peer; user = (if user = None then Option.map fst t.login else user); what }

(* ---- the login ------------------------------------------------------------------------------- *)

let mechanism = "SCRAM-SHA-256"
let nonce () = Base64.encode (Mirage_crypto_rng.generate 24)

let payload cmd =
  match Bson.get cmd "payload" with Some (Binary { data; _ }) -> data | Some (String s) -> s | _ -> raise Scram.Failed

let step ~over payload =
  Commands.values [ ("conversationId", Int 1); ("done", Bool over); ("payload", Binary { subtype = 0; data = payload }) ]

let begin_login t cmd =
  if Bson.get_string cmd "mechanism" <> Some mechanism then Query.Refused.refuse 334 "only %s is supported" mechanism;
  let first = payload cmd in
  let user = Scram.user first in
  let credential = match Hashtbl.find_opt t.endpoint.logins user with Some (c, _) -> c | None -> Scram.nobody ~secret:t.endpoint.secret user in
  let state, answer = Scram.challenge credential ~nonce:(nonce ()) first in
  t.trying <- Some (user, state);
  step ~over:false answer

let end_login t cmd =
  match t.trying with
  | None -> Query.Refused.refuse 17 "no login has begun"
  | Some (user, state) -> (
    t.trying <- None;
    match Scram.verify state (payload cmd) with
    | exception Scram.Failed -> tell t ~user Login_failed; raise Scram.Failed
    | answer ->
      t.login <- Some (user, snd (Hashtbl.find t.endpoint.logins user));
      tell t Logged_in;
      step ~over:true answer)

(* ---- commands ----------------------------------------------------------------------------------- *)

let must_log_in t = Hashtbl.length t.endpoint.logins > 0
let before_login = [ "hello"; "isMaster"; "ismaster"; "ping"; "buildInfo"; "buildinfo"; "saslStart"; "saslContinue"; "logout"; "endSessions" ]

(* a driver can begin its login with its first message, which saves one *)
let hello t cmd reply =
  if not (must_log_in t) then reply
  else
    let begun =
      match Bson.get cmd "speculativeAuthenticate" with
      | Some login -> ( match begin_login t login with parts -> [ ("speculativeAuthenticate", Codec.Parts parts) ] | exception (Scram.Failed | Query.Refused.Refused _) -> [])
      | None -> []
    in
    reply @ Commands.values [ ("saslSupportedMechs", Array [ String mechanism ]) ] @ begun

let answer t name cmd =
  if must_log_in t && t.login = None && not (List.mem name before_login) then Query.Refused.refuse 13 "Command %s requires authentication" name;
  match name with
  | "saslStart" -> begin_login t cmd
  | "saslContinue" -> end_login t cmd
  | "logout" -> t.login <- None; []
  | _ ->
    let user, roles = match t.login with Some (user, roles) -> (Some user, roles) | None -> (None, []) in
    let reply = Commands.run t.endpoint.server { user; roles; peer = t.peer; connection = t.number } cmd in
    if List.mem name [ "hello"; "isMaster"; "ismaster" ] then hello t cmd reply
    else if name = "serverStatus" then
      reply @ Commands.values [ ("connections", Bson.doc [ ("current", Int (Atomic.get t.endpoint.open_)); ("totalCreated", Int (Atomic.get numbers - 1)) ]) ]
    else reply

let names =
  [ (2, "BadValue"); (9, "FailedToParse"); (13, "Unauthorized"); (14, "TypeMismatch"); (18, "AuthenticationFailed"); (26, "NamespaceNotFound");
    (27, "IndexNotFound"); (43, "CursorNotFound"); (48, "NamespaceExists"); (59, "CommandNotFound"); (72, "InvalidOptions"); (73, "InvalidNamespace");
    (85, "IndexOptionsConflict"); (86, "IndexKeySpecsConflict"); (91, "ShutdownInProgress"); (121, "DocumentValidationFailure");
    (286, "ChangeStreamHistoryLost"); (11000, "DuplicateKey") ]

let failed code why =
  let name = Option.value ~default:(Printf.sprintf "Location%d" code) (List.assoc_opt code names) in
  Commands.values [ ("ok", Float 0.); ("errmsg", String why); ("code", Int code); ("codeName", String name) ]

let reply t cmd =
  let name = match (cmd : Bson.t) with Document ((name, _) :: _) -> name | _ -> "" in
  let db = Option.value ~default:"" (Bson.get_string cmd "$db") in
  let start = Unix.gettimeofday () in
  let reply =
    match answer t name cmd with
    | parts -> parts @ Commands.values [ ("ok", Float 1.) ]
    | exception Scram.Failed -> failed 18 "Authentication failed."
    | exception Commands.Denied ->
      tell t (Denied { command = name; db });
      failed 13 (Printf.sprintf "not authorized on %s to execute command %s" db name)
    | exception Burrow.Engine.Closed -> failed 91 "the database is closed"
    | exception ((Eio.Cancel.Cancelled _ | Out_of_memory) as e) -> raise e
    | exception e -> ( match Commands.why e with Some (code, why) -> failed code why | None -> failed 1 (Printexc.to_string e))
  in
  let seconds = Unix.gettimeofday () -. start in
  (match t.endpoint.slow_ms with
   (* one that waits for changes is meant to *)
   | Some ms when name <> "getMore" && seconds *. 1000. >= float_of_int ms -> tell t (Slow { command = name; db; seconds })
   | _ -> ());
  reply

(* who has not logged in cannot make the server hold much *)
let largest t = if must_log_in t && t.login = None then 65_536 else t.endpoint.server.max_message_bytes

let receive t from =
  Eio.Buf_read.ensure from 4;
  let length = Frame.length (Cstruct.to_string (Eio.Buf_read.peek from) ~len:4) in
  if length < 16 || length > largest t then raise (Frame.Malformed (Printf.sprintf "a message of %d bytes" length));
  Frame.parse (Eio.Buf_read.take length from)

let serve endpoint flow ~peer =
  let t = { endpoint; peer; number = Atomic.fetch_and_add numbers 1; login = None; trying = None } in
  let from = Eio.Buf_read.of_flow flow ~max_size:(endpoint.server.max_message_bytes + 1024) in
  Atomic.incr endpoint.open_;
  Fun.protect
    ~finally:(fun () -> Atomic.decr endpoint.open_)
    (fun () ->
      let rec go () =
        let message = receive t from in
        let parts = reply t message.command in
        if not message.no_reply then Eio.Flow.copy_string (Frame.reply message parts) flow;
        go ()
      in
      try go () with
      | End_of_file | Eio.Io (Eio.Net.E (Connection_reset _), _) -> ()
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e -> tell t (Broken e))
