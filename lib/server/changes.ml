open Burrow
open Query

type scope = Everything | Database of string | Collection of string * string

(* a database, and how far its log has been read *)
type source = { db : string; engine : Engine.t; mutable at : Oplog.place }

type t = {
  databases : Databases.t;
  scope : scope;
  options : Change_event.options;
  stages : Aggregate.t option;
  not_before : Clock.time; (* where it begins, if that is yet to come *)
  mutable sources : source list;
  mutable token : Resume_token.t;
  mutable ready : (Resume_token.t * string) list; (* events that were too many for the last batch *)
  mutable over : bool;
  mutable closed : bool;
}

(* ---- what it is about ------------------------------------------------------------------------------- *)

let internal = [ "admin"; "config"; "local" ]

let scope ~db ~collection spec =
  if Change_event.flag spec "allChangesForCluster" then begin
    if db <> "admin" || collection <> None then
      Refused.refuse 72 "A $changeStream with 'allChangesForCluster:true' may only be opened on the 'admin' database, and with no collection name; found %s"
        (String.concat "." (db :: Option.to_list collection));
    Everything
  end
  else if List.mem db internal then Refused.refuse 73 "$changeStream may not be opened on the internal %s database" db
  else
    match collection with
    | Some name when String.starts_with ~prefix:"system." name ->
      Refused.refuse 73 "$changeStream may not be opened on the internal %s.%s collection" db name
    | Some name -> Collection (db, name)
    | None -> Database db

let about : scope -> Change_event.about = function Everything -> Everything | Database _ -> Database | Collection (_, name) -> Collection name

(* ---- its databases ------------------------------------------------------------------------------------ *)

let new_ones t =
  let source db = Option.map (fun engine -> (db, engine)) (Databases.find t.databases db) in
  let known db = List.exists (fun s -> s.db = db) t.sources in
  match t.scope with
  | Everything -> List.filter_map (fun db -> if known db || List.mem db internal then None else source db) (Databases.names t.databases)
  | Database db | Collection (db, _) -> if t.sources = [] then Option.to_list (source db) else []

(* How far each of them is. One database is where its token is. *)
let places t = match t.scope with Everything -> List.map (fun s -> (s.db, s.at.time)) t.sources | Database _ | Collection _ -> []

let lost () = Refused.refuse 286 "Resume of change stream was not possible, as the resume point may no longer be in the oplog."
let place engine time = match Engine.oplog_at engine time with Some place -> place | None -> lost ()

(* One that was not there when the stream began is read from its beginning. *)
let look_for_more t =
  match new_ones t with
  | [] -> ()
  | found -> t.sources <- t.sources @ List.map (fun (db, engine) -> { db; engine; at = Oplog.start }) found

(* ---- beginning --------------------------------------------------------------------------------------------- *)

let fields =
  Fields.(make (Change_event.fields @ [ ("resumeAfter", Object); ("startAfter", Object); ("startAtOperationTime", Any); ("allChangesForCluster", Any) ]))

type beginning = Now | After of Resume_token.t | At of Clock.time

let beginning spec =
  let token name = Fields.object_opt spec name in
  match (token "resumeAfter", token "startAfter", Bson.get spec "startAtOperationTime") with
  | Some _, Some _, _ -> Refused.refuse 50865 "Do not specify both 'resumeAfter' and 'startAfter' in a $changeStream stage"
  | Some token, None, _ -> (
    match Resume_token.of_bson token with
    | { after_end = true; _ } ->
      Refused.refuse 260 "Attempting to resume a change stream using 'resumeAfter' is not allowed from an invalidate notification"
    | token -> After token)
  | None, Some token, _ -> After (Resume_token.of_bson token)
  | None, None, (None | Some Null) -> Now
  | None, None, Some (Timestamp { t; i }) -> At (t, i)
  | None, None, Some v -> Fields.wrong "$changeStream.startAtOperationTime" v " 'timestamp'"

let before (seconds, i) = if i > 0 then (seconds, i - 1) else (seconds - 1, 0xFFFFFFFF)

let begin_at t beginning =
  let start (db, engine) =
    if not (Engine.has_log engine) then Refused.refuse 40573 "The $changeStream stage is only supported on replica sets";
    let at =
      match beginning with
      | Now -> Engine.oplog_last engine
      | At time -> place engine (before time)
      | After { places = []; time; _ } -> place engine time
      | After { places; _ } -> place engine (Option.value ~default:(0, 0) (List.assoc_opt db places))
    in
    { db; engine; at }
  in
  t.sources <- List.map start (new_ones t);
  let time = if t.sources = [] then Clock.now () else List.fold_left (fun last s -> max last s.at.time) (0, 0) t.sources in
  t.token <- (match beginning with After token -> token | Now | At _ -> { time; after_end = false; places = places t })

(* ---- events -------------------------------------------------------------------------------------------------- *)

(* one after the other, and each stage makes one of one or drops it *)
let one_by_one = [ "$match"; "$project"; "$addFields"; "$set"; "$unset"; "$replaceRoot"; "$replaceWith"; "$redact"; "$fill" ]

let compile ?vars stages =
  let permitted name = Refused.refuse 20 "%s is not permitted in a $changeStream pipeline" name in
  let kept = function
    | Bson.Document [ ("$changeStreamSplitLargeEvent", _) ] -> false
    | Document [ (("$count" | "$sortByCount" | "$bucket" | "$bucketAuto"), _) ] -> permitted "$group"
    | Document [ (("$collStats" | "$indexStats" | "$currentOp" | "$listSessions" | "$listLocalSessions" | "$planCacheStats") as name, _) ] -> permitted name
    | Document [ (name, _) ] as stage when not (List.mem name one_by_one) -> (
      match Aggregate.compile [ stage ] with exception (Refused.Refused (40324, _) as unknown) -> raise unknown | _ | (exception Refused.Refused _) -> permitted name)
    | _ -> true
  in
  match List.filter kept stages with [] -> None | stages -> Some (Aggregate.compile ?vars stages)

let find engine name id =
  match Engine.collection_opt engine name with
  | None -> None
  | Some c -> (
    let cursor = Engine.cursor engine ~limit:1 c (Bson.doc [ ("_id", Bson.doc [ ("$eq", id) ]) ]) in
    match Engine.next_encoded cursor ~docs:1 ~bytes:max_int with doc :: _ -> Some doc | [] -> None)

let piped stages token (fields : Answer.t) =
  let event = Codec.decode (Codec.assemble fields) in
  let kept event' =
    if Bson.get event' "_id" <> Some token then
      Refused.refuse 280
        "Encountered an event whose _id field, which contains the resume token, was modified by the pipeline. Modifying the _id field of an event makes it impossible to resume the stream from that point. Only transformations that retain the unmodified _id field are allowed. Expected: %s but found: %s"
        (Shown.value (Bson.doc [ ("_id", token) ]))
        (Shown.value (match Bson.get event' "_id" with Some id -> Bson.doc [ ("_id", id) ] | None -> Bson.doc []));
    Codec.encode event'
  in
  List.map kept (Aggregate.run stages (Seq.return event))

let add_entry t source (e : Oplog.entry) =
  let time = e.time in
  source.at <- { lsn = e.lsn; time };
  let add ({ fields; ends } : Change_event.t) =
    let token : Resume_token.t = { time; after_end = ends; places = places t } in
    let id = Resume_token.to_bson token in
    let fields = ("_id", Codec.Value id) :: fields in
    (* what is renamed says first where to *)
    let fields = match fields with id :: (("to", _) as into) :: rest -> into :: id :: rest | fields -> fields in
    let events = match t.stages with None -> [ Codec.assemble fields ] | Some stages -> piped stages id fields in
    if ends then t.over <- true;
    List.map (fun event -> (token, event)) events
  in
  if time < t.not_before then []
  else List.concat_map add (Change_event.of_entry t.options ~about:(about t.scope) ~db:source.db ~find:(find source.engine) e)

(* ---- reading ---------------------------------------------------------------------------------------------------- *)

let at_once = 1000
let most_bytes = 16 * 1024 * 1024

(* Several logs are read in the order of their times, and only as far as all of them have been read. *)
let read t ~docs =
  let ns = match t.scope with Collection (_, name) -> Some name | Everything | Database _ -> None in
  let looked source =
    match Engine.oplog_read source.engine ~after:source.at ?ns ~bytes:most_bytes (min at_once (max 1 docs)) with
    | Some found -> (source, found)
    | None -> lost ()
  in
  let found = List.map looked t.sources in
  let moved = List.exists (fun (source, (_, (place : Oplog.place))) -> place.lsn <> source.at.lsn) found in
  if moved then begin
    let more source (place : Oplog.place) = t.scope = Everything && Int64.compare (Engine.oplog_lsn source.engine) place.lsn > 0 in
    let until = List.fold_left (fun until (source, (_, (place : Oplog.place))) -> if more source place then min until place.time else until) (max_int, 0) found in
    let some = List.concat_map (fun (source, (entries, _)) -> List.map (fun (e : Oplog.entry) -> (e.time, source, e)) entries) found in
    let some = List.filter (fun (time, _, _) -> time <= until) some in
    let in_order = match t.sources with [ _ ] -> some | _ -> List.stable_sort (fun (a, _, _) (b, _, _) -> compare a b) some in
    let rec all = function (_, source, e) :: rest when not t.over -> let events = add_entry t source e in events @ all rest | _ -> [] in
    t.ready <- all in_order;
    if not t.over then
      List.iter (fun (source, (_, (place : Oplog.place))) -> if place.time <= until && Int64.compare place.lsn source.at.lsn > 0 then source.at <- place) found
  end;
  moved

(* Behind an end that is as long as nothing else has happened. *)
let behind_all t : Resume_token.t =
  let time = List.fold_left (fun last s -> max last s.at.time) t.token.time t.sources in
  { time; after_end = t.over || (t.token.after_end && time = t.token.time); places = places t }

(* until something is written, or perhaps a database is there that was not *)
let await t seconds =
  let written s () = Engine.oplog_await s.engine ~after:s.at.lsn in
  let looking = if t.scope = Everything || t.sources = [] then Float.min seconds 0.1 else seconds in
  Eio.Fiber.any ((fun () -> Eio_unix.sleep looking) :: List.map written t.sources)

let take t ~docs =
  let rec go n bytes = function
    | (token, event) :: rest when n > 0 && (bytes = 0 || bytes + String.length event <= most_bytes) ->
      t.token <- token;
      let events, rest = go (n - 1) (bytes + String.length event) rest in
      (event :: events, rest)
    | rest -> ([], rest)
  in
  let events, rest = go docs 0 t.ready in
  t.ready <- rest;
  if rest = [] then t.token <- behind_all t;
  events

let next t ?(pace = ignore) ~docs ~wait () =
  let until = Unix.gettimeofday () +. wait in
  let rec go () =
    if t.closed then Refused.refuse 237 "the cursor was killed";
    look_for_more t;
    let moved = t.ready = [] && (not t.over) && read t ~docs in
    match take t ~docs with
    | [] when not t.over ->
      let left = until -. Unix.gettimeofday () in
      if left <= 0. then []
      else begin
        if moved then pace () else await t left;
        go ()
      end
    | events -> events
  in
  if docs <= 0 then [] else go ()

(* Who has heard of the end of a collection only, or of a database, is still to hear that the stream ends with it. *)
let end_again t (token : Resume_token.t) source =
  let place : Oplog.place = { lsn = Int64.pred source.at.lsn; time = source.at.time } in
  match Engine.oplog_read source.engine ~after:place 1 with
  | Some ([ ({ op = Command; _ } as e) ], _) when e.time = token.time ->
    t.ready <- List.filter (fun ((token : Resume_token.t), _) -> token.after_end) (add_entry t source e)
  | _ -> ()

let open_ databases scope ?vars spec stages =
  Fields.check_all fields "$changeStream" spec;
  let options = Change_event.options spec and beginning = beginning spec in
  let not_before = match beginning with At time -> time | Now | After _ -> (0, 0) in
  let t =
    { databases; scope; options; stages = compile ?vars stages; not_before; sources = []; token = { time = (0, 0); after_end = false; places = [] }; ready = [];
      over = false; closed = false }
  in
  begin_at t beginning;
  (match beginning with After ({ after_end = false; _ } as token) -> List.iter (end_again t token) t.sources | Now | At _ | After _ -> ());
  t

let close t = t.closed <- true
let resume_token t = Resume_token.to_bson t.token
let at_end t = t.over && t.ready = []
