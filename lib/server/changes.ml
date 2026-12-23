open Burrow
open Query

type event = { token : Resume_token.t; sent : string option (* nothing if the stages have dropped it *) }

(* a database, and up to where its log is done with *)
type source = { db : string; engine : Engine.t; mutable at : Oplog.place }

type t = {
  databases : Databases.t;
  asked : Change_options.t;
  beginning : Resume_token.t;
  stages : Change_stages.t;
  mutable sources : source list option; (* none before the time has come at which it begins *)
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

(* Some of the names that one can ask for no collection can have. *)
let collection t source =
  match t.asked.scope with
  | Everything | Database _ -> None
  | Collection (_, name) -> ( match Engine.collection source.engine name with c -> Some c | exception Refused.Refused _ -> None)

(* ---- the events of an entry ------------------------------------------------------------------------------ *)

let find t source (e : Oplog.entry) =
  match Engine.collection_opt source.engine e.ns with
  | Some c when Engine.uuid c = e.uuid || not t.asked.events.same_collection -> Engine.get source.engine c e.id
  | _ -> None

let token (e : Oplog.entry) ?fragment ~ends () : Resume_token.t = { time = e.time; event = Some { index = e.index; uuid = e.uuid; ends; fragment } }

let told t source (e : Oplog.entry) =
  Change_event.of_entry t.asked.events ~about:(about t) ~db:source.db ~id:(fun ~ends -> Resume_token.to_bson (token e ~ends ())) ~find:(find t source) e

let to_send t e ({ fields; ends } : Change_event.t) =
  let token = token e ~ends in
  match Change_stages.run t.stages ~token:(Resume_token.to_bson (token ())) fields with
  | None -> [ { token = token (); sent = None } ]
  | Some fields when Change_stages.split t.stages && Fragments.are_needed fields ->
    let parts = Fragments.of_event fields ~id:(fun n -> Resume_token.to_bson (token ~fragment:n ())) in
    List.mapi (fun n part -> { token = token ~fragment:n (); sent = Some (Codec.assemble part) }) parts
  | Some fields ->
    let event = Codec.assemble fields in
    Fragments.check_whole event;
    [ { token = token (); sent = Some event } ]

let events t source e = List.concat_map (to_send t e) (told t source e)

(* ---- beginning --------------------------------------------------------------------------------------------- *)

let lost () = Refused.refuse 286 "Resume of change stream was not possible, as the resume point may no longer be in the oplog."
let place engine time = match Engine.oplog_at engine time with Some place -> place | None -> lost ()

(* The entry that an event is from, if it is in this log. *)
let entry_of t time (event : Resume_token.event) source =
  let read first = Engine.oplog_read source.engine ~after:(first + event.index - 1) 1 in
  match Option.bind (Engine.oplog_transaction source.engine time) read with
  | Some ([ e ], _) when e.time = time && e.uuid = event.uuid && List.exists (fun (told : Change_event.t) -> told.ends = event.ends) (told t source e) ->
    Some (source, e)
  | _ -> None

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

(* Two databases can have the same time, and then they are in the order of their names. *)
let begin_behind t (token : Resume_token.t) event sources =
  match List.find_map (entry_of t token.time event) sources with
  | None -> t.missing <- Some token
  | Some (its, e) ->
    List.iter (fun source -> if source.db < its.db then source.at <- place source.engine token.time) sources;
    its.at <- { lsn = e.lsn; time = e.time };
    t.rest <- behind event (events t its e)

(* All that is earlier than this time is done with. *)
let begin_reading_at engine time = place engine (max Clock.none (time - 1))

let begin_at t (token : Resume_token.t) =
  let sources = List.map (fun (db, engine) -> { db; engine; at = begin_reading_at engine token.time }) (there t) in
  Option.iter (fun event -> begin_behind t token event sources) token.event;
  t.sources <- Some sources

(* As long as nothing comes that would be behind the missing one, nothing is lost. *)
let check_found t (e : Oplog.entry) events =
  match t.missing with
  | None -> events
  | Some ({ event; _ } as token) ->
    if events <> [] && (e.time, e.index) > (token.time, (Option.get event).index) then
      Refused.refuse 280 "cannot resume stream; the resume token was not found. %s" (Shown.closely (Resume_token.to_bson token));
    []

let open_ databases (asked : Change_options.t) stages =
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
  { databases; asked; beginning; stages; sources = None; missing = None; rest = []; token = beginning; over = false }

(* The databases as they are by now. One that was made meanwhile has nothing that is earlier than what was told. *)
let sources t ~now =
  if t.sources = None && t.beginning.time - 1 <= now then begin_at t t.beginning;
  let begun known =
    let is_new (db, _) = not (List.exists (fun source -> source.db = db) known) in
    let more = List.map (fun (db, engine) -> { db; engine; at = begin_reading_at engine t.token.time }) (List.filter is_new (there t)) in
    if more <> [] then t.sources <- Some (known @ more);
    known @ more
  in
  Option.fold ~none:[] ~some:begun t.sources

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

(* What was read of a log and is not told yet. At first no more than was asked for, and then more, for it was not for this stream. *)
type reading = { source : source; only : Engine.collection option; bytes : int; mutable at_once : int; mutable entries : Oplog.entry list; mutable upto : Oplog.place }

let least_bytes = 1024 * 1024
let most_at_once = 1000

let begin_reading t ~docs ~among source =
  { source; only = collection t source; bytes = max least_bytes (most_bytes / among); at_once = 1 + (min docs most_at_once / among); entries = []; upto = source.at }

let left_behind (at : Oplog.place) =
  Refused.refuse 136
    "Executor error during getMore :: caused by :: CollectionScan died due to failure to restore tailable cursor position. Last seen record id: RecordId(%d)" at.time

(* the next entry, or none if all that is there has been read *)
let rec peek ~pace r =
  match r.entries with
  | e :: _ -> Some e
  | [] -> (
    pace ();
    r.source.at <- r.upto;
    match Engine.oplog_read r.source.engine ~after:r.upto.lsn ?of_:r.only ~bytes:r.bytes ~durable:true r.at_once with
    | None -> left_behind r.upto
    | Some (_, upto) when upto.lsn = r.upto.lsn -> None
    | Some (entries, upto) ->
      r.at_once <- min most_at_once (4 * r.at_once);
      r.entries <- entries;
      r.upto <- upto;
      peek ~pace r)

(* The earliest of all, but not one that is later than what another log can still get. *)
let earliest ~pace ~settled readings =
  let earlier best r =
    match (peek ~pace r, best) with
    | None, best -> best
    | Some e, _ when e.time > settled -> best
    | Some e, Some (_, (b : Oplog.entry)) when b.time <= e.time -> best
    | Some e, _ -> Some (r, e)
  in
  List.fold_left earlier None readings

let settled sources ~now =
  match sources with
  | [] | [ _ ] -> max_int
  | several -> List.fold_left (fun time source -> min time (Engine.oplog_settled source.engine ~now)) max_int several

let read t batch sources ~now ~pace ~docs =
  let settled = settled sources ~now in
  let readings = List.map (begin_reading t ~docs ~among:(List.length sources)) sources in
  let rec go () =
    pace ();
    match earliest ~pace ~settled readings with
    | Some (r, e) ->
      r.entries <- List.tl r.entries;
      r.source.at <- { lsn = e.lsn; time = e.time };
      tell t batch (check_found t e (events t r.source e));
      if batch.room > 0 && t.rest = [] && not t.over then go ()
    | None ->
      (* what has been looked at since the last event was not for this stream *)
      let last = List.fold_left (fun last source -> max last source.at.time) Clock.none sources in
      if last > t.token.time || (last = t.token.time && t.token.event = None) then t.token <- { time = last + 1; event = None }
  in
  go ()

let next t ?(pace = ignore) ~docs () =
  let batch = { events = []; room = docs; bytes = 0 } in
  if docs > 0 && not t.over then begin
    let now = Clock.now () in
    let sources = sources t ~now in
    tell t batch t.rest;
    if batch.room > 0 && t.rest = [] && not t.over then read t batch sources ~now ~pace ~docs
  end;
  List.rev batch.events

let await t ~seconds look =
  match (t.asked.scope, t.sources) with
  | (Database _ | Collection _), Some [ source ] -> Engine.await source.engine ?of_:(collection t source) ~seconds look
  | _ -> Databases.await t.databases ~seconds look

let token t = Resume_token.to_bson t.token
let at_end t = t.over
