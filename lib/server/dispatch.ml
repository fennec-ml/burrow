open Burrow
open Query

(* ---- what a command belongs to ------------------------------------------------------------------------- *)

type part = Itself | Numbered of string * int64 | Statement of { session : string; number : int64; first : bool }

let part_of (c : Commands.t) cmd ~session =
  let number = Fields.long cmd "txnNumber" and there = Fields.there cmd in
  if Fields.flag cmd "autocommit" then Refused.refuse 72 "Specifying autocommit=true is not allowed.";
  if there "startTransaction" then begin
    if not (there "autocommit") then Refused.refuse 72 "'startTransaction' field requires 'autocommit' field to also be specified";
    if not (Fields.flag cmd "startTransaction") then Refused.refuse 72 "Specifying startTransaction=false is not allowed."
  end;
  match (number, session) with
  | None, _ when there "autocommit" -> Refused.refuse 72 "'autocommit' field requires a transaction number to also be specified"
  | None, _ -> Itself
  | Some _, None -> Refused.refuse 72 "Transaction number requires a session ID to also be specified"
  | Some number, _ when number < 0L -> Refused.refuse 72 "Transaction number cannot be negative"
  | Some _, _ when c.transaction = Ends && there "autocommit" -> Itself
  | Some number, Some session when there "autocommit" -> Statement { session; number; first = there "startTransaction" }
  | Some number, Some session when c.retryable -> Numbered (session, number)
  | Some _, _ ->
    Refused.refuse 50768
      "txnNumber may only be provided for multi-document transactions and retryable write commands. autocommit:false was not provided, and %s is not a retryable write command."
      c.name

(* ---- who may ----------------------------------------------------------------------------------------------- *)

(* and whether it writes *)
let admit (ask : Ask.t) (c : Commands.t) =
  let writes = match c.kind with Writes -> true | Perhaps_writes writes -> writes ask | Reads -> false in
  if c.admin && ask.db <> "admin" then Refused.refuse 13 "%s may only be run against the admin database." c.name;
  Access.check ask ~name:c.name;
  if writes && ask.server.read_only then Refused.refuse 13 "this endpoint is read only";
  writes

(* ---- when the database is dropped meanwhile -------------------------------------------------------------------- *)

(* Then its engine is closed, and there may be another one by now. *)
let rec wherever_it_is ?(tries = 10) f = match f () with v -> v | exception Engine.Closed when tries > 0 -> wherever_it_is ~tries:(tries - 1) f

let in_one_state f = match f () with v -> v | exception Engine.Closed -> Refused.refuse 246 "the database was dropped"

(* ---- in a transaction ------------------------------------------------------------------------------------------ *)

let statement (ask : Ask.t) (c : Commands.t) ~writes ~key ~number ~first =
  (match c.transaction with Outside why -> Refused.refuse 263 "%s" why | Inside | Ends -> ());
  if Fields.there ask.cmd "writeConcern" then Refused.refuse 72 "writeConcern is not allowed within a multi-statement transaction";
  if Fields.there ask.cmd "readConcern" && not first then
    Refused.refuse 72 "Only the first command in a transaction may specify a readConcern";
  if first && c.name = "killCursors" then Refused.refuse 263 "Cannot run killCursors as the first operation in a multi-document transaction.";
  let server = ask.server in
  let way =
    match c.about ask with
    | [ db ] when db = "local" || db = "config" -> Refused.refuse 263 "Cannot run command against the '%s' database in a transaction." db
    | [ db ] -> fun _ -> Server.way server db
    | [] -> fun t -> ( match Transaction.where t with Some way -> way | None -> Server.way server ask.db)
    | _ -> Refused.refuse 263 "a transaction of Burrow stays within one database"
  in
  let s = Session.get server.sessions key in
  Eio.Mutex.use_ro s.lock (fun () ->
      let t = (if first then Session.begin_transaction else Session.open_transaction) s number ask.cmd in
      if first then Metrics.begun server.metrics;
      let again place = c.run { ask with place = Some place } in
      let ends () = Metrics.aborted server.metrics ~since:(Transaction.began t); Cursors.end_transaction server.cursors key in
      Fun.protect
        (fun () -> Transaction.run ~sw:server.sw t (way t) ask.running ~writes ~size:ask.size again)
        ~finally:(fun () -> if Transaction.is_over t then ends ()))

let numbered (ask : Ask.t) (c : Commands.t) ~key ~number =
  let s = Session.get ask.server.sessions key in
  Eio.Mutex.use_ro s.lock (fun () ->
      let perhaps = Session.begin_write s number in
      c.run { ask with retry = Some { number; perhaps } })

(* ---- from a snapshot --------------------------------------------------------------------------------------------- *)

(* A collection or an index may come or go while it is read, and then another one does as well. *)
let from_snapshot (ask : Ask.t) (c : Commands.t) =
  let at = Concerns.time_of ask.cmd in
  let rec go tries =
    let state = Snapshots.take ask.server.snapshots (Server.find ask.server ask.db) at in
    match Ask.within ask (Some state) c.run with
    | answer -> answer
    | exception Refused.Refused (246, _) when at = None && tries > 0 -> go (tries - 1)
  in
  go 10

(* ---- all of it ---------------------------------------------------------------------------------------------------- *)

let find cmd =
  let name = match cmd with Bson.Document ((name, _) :: _) -> name | _ -> "" in
  match Commands.find name with Some c -> c | None -> Refused.refuse 59 "no such command: '%s'" name

let with_concern (ask : Ask.t) (c : Commands.t) ~writes ~in_transaction f =
  let ends = writes || c.transaction = Ends and might = match c.kind with Perhaps_writes _ -> true | Reads | Writes -> false in
  if Fields.there ask.cmd "writeConcern" && not (ends || might) then Refused.refuse 72 "Command does not support writeConcern";
  match Concerns.of_write ask.server ask.cmd with
  | Some concern when ends && not in_transaction -> (
    let satisfied () = Concerns.satisfy concern ask.server (c.about ask) in
    match f () with
    | answer -> answer @ Answer.values (satisfied ())
    (* a part of it may have been done *)
    | exception e -> ( match Answer.error e with Some e -> raise (Answer.Failed { e with more = e.more @ satisfied () }) | None -> raise e))
  | _ -> f ()

(* only who profiles wants to know of each statement *)
let begin_to_see server name = Seen.start ~each:(Profiler.is_on server && List.mem name [ "update"; "delete"; "bulkWrite" ]) ()

(* what came beside a command is there, and has been looked at *)
let with_documents documents cmd = if documents = [] then cmd else Bson.Document (Bson.fields cmd @ [ ("documents", Array []) ])

let ask_of server (peer : Peer.t) running ~size ~documents cmd (c : Commands.t) : Ask.t =
  Fields.check c.fields c.name (with_documents documents cmd);
  Options.check cmd;
  Stable.check ~needed:server.Server.tuning.needs_version ~name:c.name cmd;
  let db = match Fields.text cmd "$db" with Some db -> db | None -> Fields.missing c.name "$db" in
  if db = "" then Refused.refuse 73 "Invalid database name: ''";
  if String.contains db '.' then Refused.refuse 73 "'.' is an invalid character in a db name: %s" db;
  let session = Option.map (fun lsid -> Session.key ~owner:peer.owner (Option.get (Bson.get lsid "id"))) (Fields.object_opt cmd "lsid") in
  Option.iter (fun (doing : Peer.doing) -> doing.session <- session) peer.doing;
  Option.iter (Session.use server.sessions) session;
  { server; peer; running; db; name = (match cmd with Document ((name, _) :: _) -> name | _ -> c.name); cmd; documents; size; session; place = None; snapshot = None;
    retry = None; seen = begin_to_see server c.name }

let perform (ask : Ask.t) (c : Commands.t) =
  let { Ask.server; cmd; running; _ } = ask in
  let part = part_of c cmd ~session:ask.session in
  let writes = admit ask c in
  if ask.name <> "getMore" then Option.iter (fun seconds -> Running.limit running seconds; Running.check running) (Options.time_limit cmd);
  let in_transaction = match part with Statement _ -> true | Itself | Numbered _ -> false in
  Concerns.check_read server cmd ~name:c.name ~levels:c.levels ~in_transaction;
  Concerns.catch_up server cmd ~db:ask.db;
  if writes && Frozen.count server.frozen > 0 then Running.(waiting running (fun () -> in_turn running (fun come -> Frozen.await server.frozen; come ())));
  Option.iter (fun kind -> Counts.add server.counts kind 1) c.counts;
  if not in_transaction then Profiler.settle ask;
  let answer =
    with_concern ask c ~writes ~in_transaction (fun () ->
        match part with
        (* a cursor goes on in the one that it has *)
        | Itself when Concerns.is_of_snapshot ask.cmd && c.name <> "getMore" -> in_one_state (fun () -> from_snapshot ask c)
        | Itself -> wherever_it_is (fun () -> c.run ask)
        | Numbered (key, number) -> wherever_it_is (fun () -> numbered ask c ~key ~number)
        | Statement { session = key; number; first } -> in_one_state (fun () -> statement ask c ~writes ~key ~number ~first))
  in
  (* the documents of users and roles can be written as any other, which is how a dump is restored *)
  if writes && ask.db = Accounts.home && List.mem Accounts.home (c.about ask) then Accounts.all_changed server.accounts;
  answer

(* a cursor goes on with what was counted when it began *)
let note_what_it_read (ask : Ask.t) =
  let server = ask.server and efforts = Seen.efforts ask.seen in
  if ask.name = "getMore" then Metrics.went_on server.metrics efforts
  else begin
    let tailable = Fields.flag ask.cmd "tailable" in
    Metrics.looked server.metrics ~tailable efforts;
    List.iter (fun effort -> List.iter (Index_uses.note server.uses ~tailable) (Effort.looks effort)) efforts
  end

let tell_what_does_not_fit (ask : Ask.t) =
  let tell (m : Seen.misfit) = Peer.tell ask.peer (Unfit { ns = m.ns; document = m.document; why = Misfit.info ?collation:m.collation ~rule:m.rule m.document; taken = m.taken }) in
  List.iter tell (Seen.misfits ask.seen)

let run server peer running ~size ~documents cmd =
  let refused : exn -> Answer.error = function
    | Engine.Closed -> { code = 91; why = "the database is closed"; more = [] }
    | e -> (
      match Answer.error e with
      | Some e -> Answer.labelled (Labels.of_error cmd e.code) e
      | None -> raise e)
  in
  let done_ ask c result = note_what_it_read ask; tell_what_does_not_fit ask; Profiler.note ask ~about:c.Commands.about result in
  match let c = find cmd in Access.check_login server peer ~name:c.name; (ask_of server peer running ~size ~documents cmd c, c) with
  | exception e -> Answer.refused (refused e)
  | ask, c -> (
    match Running.work running (fun () -> perform ask c) with
    | answer -> let answer = answer @ Answer.values [ ("ok", Float 1.) ] in done_ ask c (Ok answer); answer
    | exception e -> let e = refused e in done_ ask c (Error e); Answer.refused e)
