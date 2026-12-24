open Burrow
open Query

type event = { token : Resume_token.t; sent : string option (* nothing if the stages have dropped it *) }

type t = {
  databases : Databases.t;
  listener : Listeners.listener;
  asked : Change_options.t;
  beginning : Resume_token.t;
  stages : Change_stages.t;
  mutable sources : Logs.source list option; (* none before the time has come at which it begins *)
  mutable missing : Resume_token.t option; (* no event has this one, behind which it was to begin *)
  mutable rest : event list; (* of an entry that is done with but for these, which had no room *)
  mutable token : Resume_token.t;
  mutable over : bool;
}

(* ---- its databases ------------------------------------------------------------------------------------ *)

let there t =
  match t.asked.scope with
  | Everything -> List.filter (fun (db, _) -> not (List.mem db Change_options.internal)) (Databases.all t.databases)
  | Database db | Collection (db, _) -> List.map (fun engine -> (db, engine)) (Option.to_list (Databases.find t.databases db))

(* Without a replica set nobody may have wanted a log so far. *)
let keep_logs databases (scope : Change_options.scope) =
  if Databases.logs databases = None then
    match scope with
    | Everything -> Databases.keep_logs databases ()
    | Database db | Collection (db, _) ->
      let engine = Databases.get databases db in
      if Engine.log engine = None then Engine.keep_log engine (Some Oplog.usual)

let about t : Change_event.about =
  match t.asked.scope with Everything -> Everything | Database _ -> Database | Collection (_, name) -> Collection name

(* The logs of those that are not known yet, from a place in each on. *)
let sources_from t known ~at =
  Logs.joined known (there t) (fun db engine -> let at = at engine in { db; engine; way = Listeners.hear t.listener ~db engine; at })

(* ---- the events of an entry ------------------------------------------------------------------------------ *)

let told t (source : Logs.source) e = Change_event.of_entry t.asked.events ~about:(about t) ~db:source.db source.engine e

let to_send t e ({ ends; _ } as event : Change_event.t) =
  let token = Resume_token.of_entry e ~ends in
  match Change_stages.run t.stages ~token:(Resume_token.to_bson token) event with
  | None -> [ { token; sent = None } ]
  | Some fields when Change_stages.split t.stages && Fragments.are_needed fields ->
    let token fragment = Resume_token.of_entry e ~fragment ~ends in
    let parts = Fragments.of_event fields ~id:(fun n -> Resume_token.to_bson (token n)) in
    List.mapi (fun n part -> { token = token n; sent = Some (Codec.assemble part) }) parts
  | Some fields ->
    let event = Codec.assemble fields in
    Fragments.check_whole event;
    [ { token; sent = Some event } ]

let events t source e = List.concat_map (to_send t e) (told t source e)

(* ---- beginning --------------------------------------------------------------------------------------------- *)

let lost () = Refused.refuse 286 "Resume of change stream was not possible, as the resume point may no longer be in the oplog."
let place engine time = match Engine.oplog_at engine time with Some place -> place | None -> lost ()

(* The entry that an event is from, if it is in this log. *)
let entry_of t time (event : Resume_token.event) (source : Logs.source) =
  let ( let* ) = Option.bind in
  let read lsn = match Engine.oplog_read source.engine ~after:(lsn - 1) 1 with Some ([ e ], _) when e.time = time -> Some e | _ -> None in
  let* first = Engine.oplog_transaction source.engine time in
  let* head = read first in
  let* e = if event.index < Oplog.nth head then None else read (first + event.index - Oplog.nth head) in
  if e.uuid = event.uuid && List.exists (fun (told : Change_event.t) -> told.ends = event.ends) (told t source e) then Some (source, e) else None

(* What comes after an event, or after a part of it, among all that are of its entry. *)
let behind (last : Resume_token.event) events =
  let is_to_come { token; sent } =
    match (Option.get token.event, last) with
    | { ends = true; _ }, { ends = false; _ } -> true
    | { ends = false; _ }, { ends = true; _ } | _, { fragment = None; _ } -> false
    | { fragment = Some n; _ }, { fragment = Some last; _ } -> n > last
    | { fragment = None; _ }, { fragment = Some _; _ } ->
      if sent <> None then
        Refused.refuse 280 "Attempted to resume from a split event fragment, but the event in the resumed stream was not large enough to be split";
      false
  in
  List.filter is_to_come events

(* What several databases have of one time is in the order of their names. *)
let begin_behind t (token : Resume_token.t) event sources =
  match List.find_map (entry_of t token.time event) sources with
  | None -> t.missing <- Some token
  | Some (its, e) ->
    List.iter (fun (source : Logs.source) -> if source.db < its.db then source.at <- place source.engine token.time) sources;
    its.at <- { lsn = e.lsn; time = e.time };
    t.rest <- behind event (events t its e)

(* All that is earlier than this time is done with. *)
let begin_reading_at engine time = place engine (max Clock.none (time - 1))

let begin_at t (token : Resume_token.t) =
  let sources = sources_from t [] ~at:(fun engine -> begin_reading_at engine token.time) in
  Option.iter (fun event -> begin_behind t token event sources) token.event;
  t.sources <- Some sources

(* As long as nothing comes that would be behind the missing one, nothing is lost. *)
let check_found t (e : Oplog.entry) events =
  match t.missing with
  | None -> events
  | Some ({ event; _ } as token) ->
    if events <> [] && (e.time, Oplog.nth e) > (token.time, (Option.get event).index) then
      Refused.refuse 280 "cannot resume stream; the resume token was not found. %s" (Message.closely (Resume_token.to_bson token));
    []

let open_ databases listeners (asked : Change_options.t) stages =
  keep_logs databases asked.scope;
  let beginning : Resume_token.t =
    match asked.beginning with
    | Now -> { time = Clock.now () + 1; event = None }
    | At time -> { time; event = None }
    | Behind token -> token
  in
  (match beginning.event with
   | Some { fragment = Some _; _ } when not (Change_stages.split stages) ->
     Refused.refuse 280 "To resume from a split event, the $changeStream pipeline must include a $changeStreamSplitLargeEvent stage"
   | _ -> ());
  let collection = match asked.scope with Collection (_, name) -> Some name | Database _ | Everything -> None in
  let listener = Listeners.join listeners ~collection asked.events stages in
  { databases; listener; asked; beginning; stages; sources = None; missing = None; rest = []; token = beginning; over = false }

(* The databases as they are by now. One that was made meanwhile has nothing that is earlier than what was told. *)
let sources t ~now =
  if t.sources = None && t.beginning.time - 1 <= now then begin_at t t.beginning;
  t.sources <- Option.map (sources_from t ~at:(fun engine -> begin_reading_at engine t.token.time)) t.sources;
  Option.value ~default:[] t.sources

(* ---- a batch ---------------------------------------------------------------------------------------------------- *)

(* a reply holds 16 MB *)
let most_bytes = 16 * 1024 * 1024

type batch = { mutable events : string list; mutable room : int; mutable bytes : int }

let add t batch { token; sent } =
  let ends = match token.event with Some { ends; _ } -> ends | None -> false in
  if ends then t.over <- true;
  if ends || sent <> None then t.token <- token;
  Option.iter (fun event -> batch.events <- event :: batch.events; batch.room <- batch.room - 1; batch.bytes <- batch.bytes + String.length event) sent

let fits batch = function
  | { sent = Some event; _ } -> batch.room > 0 && (batch.events = [] || batch.bytes + String.length event <= most_bytes)
  | { sent = None; _ } -> true

(* those that there is room for, and the others the next time *)
let rec tell t batch = function
  | event :: rest when fits batch event -> add t batch event; tell t batch rest
  | rest -> t.rest <- rest

(* ---- reading ------------------------------------------------------------------------------------------------------ *)

let read t batch sources ~now ~pace ~docs =
  let logs = Logs.read ~now ~docs sources in
  let rec go () =
    pace ();
    match Logs.next ~pace logs with
    | Some (source, e) ->
      tell t batch (check_found t e (events t source e));
      if batch.room > 0 && t.rest = [] && not t.over then go ()
    | None ->
      (* What came behind the last event was not for this stream. An answer without one says until when nothing has happened. So who waits for
         something that has not happened after all finds out, too: sooner or later this is behind any time that the server has told before. After
         an event it is no later than what was written, as from a MongoDB server: if that was all, the token is that of the event. *)
      let told = Logs.told logs in
      let until = if batch.events = [] then told else min told (Logs.latest logs) in
      if until > t.token.time then t.token <- { time = until; event = None }
  in
  go ()

let next t ?(pace = ignore) ~docs () =
  let batch = { events = []; room = docs; bytes = 0 } in
  if docs > 0 && not t.over then begin
    Listeners.present t.listener @@ fun () ->
    let now = Clock.now () in
    let sources = sources t ~now in
    tell t batch t.rest;
    if batch.room > 0 && t.rest = [] && not t.over then read t batch sources ~now ~pace ~docs
  end;
  List.rev batch.events

(* so many seconds before it begins, if that is yet to come *)
let begins_in t =
  let seconds () = Int64.to_float (Clock.milliseconds t.beginning.time) /. 1000. -. Unix.gettimeofday () in
  if t.sources = None then Float.max 0. (seconds ()) +. 0.001 else infinity

(* What is for it wakes it, and a database that it does not know yet. When the time is over it looks once more, for the token is to say until when
   nothing has happened. *)
let await t ~seconds look =
  let until = Unix.gettimeofday () +. seconds in
  let rec go () =
    let left = until -. Unix.gettimeofday () and before = begins_in t in
    match Listeners.await t.listener ~seconds:(Float.min left before) look with
    | None -> if before < left then go () else look ()
    | found -> found
  in
  match (t.asked.scope, t.sources) with
  | (Database _ | Collection _), Some [ _ ] -> go ()
  | _ -> Databases.noticing t.databases (fun () -> Listeners.wake t.listener) go

let token t = Resume_token.to_bson t.token
let at_end t = t.over

let close t =
  t.over <- true;
  Listeners.leave t.listener
