open Burrow
open Query

(* a part of the log in which there is something for him *)
type part = { first : int; mutable last : Oplog.place }

(* what a listener hears of one log *)
type ear = {
  stages : Change_stages.t;
  bell : Bell.t;
  since : Oplog.place; (* up to there he has to look by himself *)
  told : part Queue.t;
  mutable newest : part option; (* the last of these *)
}

(* Those who ask something of an event are together if they see the same of it. To the others it is all one what they would see. *)
type audience = { options : Change_event.options option; routes : ear Routes.t }

type log = {
  db : string;
  engine : Engine.t;
  audiences : (string option, audience list) Hashtbl.t; (* by the collection, or none if they hear of all *)
  turn : Eio.Mutex.t; (* of the one who reads *)
  news : (ear * part) Queue.t; (* what was found and not told yet, for the disk does not have it *)
  mutable reached : Oplog.place; (* up to there it was read *)
  mutable at : Oplog.place; (* and up to there everybody has been told *)
  deserted : unit Eio.Promise.t;
  desert : unit Eio.Promise.u;
}

type t = { sw : Eio.Switch.t; logs : (string, log) Hashtbl.t }

type place = { log : log; audience : audience; route : ear Routes.route }

type listener = {
  all : t;
  collection : string option;
  options : Change_event.options;
  stages : Change_stages.t;
  bell : Bell.t;
  mutable places : place list; (* one in each log *)
}

let make ~sw = { sw; logs = Hashtbl.create 8 }

(* ---- telling ------------------------------------------------------------------------------------------------ *)

let most_parts = 100

(* One who is slow is not to need more and more room. So what is too much for him gets into the last part, with all that is before it. *)
let tell ((ear : ear), news) =
  (match ear.newest with
   | Some part when news.last.lsn <= part.last.lsn -> ()
   | Some part when news.first = part.last.lsn + 1 || Queue.length ear.told = most_parts -> part.last <- news.last
   | _ -> Queue.add news ear.told; ear.newest <- Some news);
  Bell.ring ear.bell

let audiences log collection = Option.value ~default:[] (Hashtbl.find_opt log.audiences collection)
let everybody log f = Hashtbl.iter (fun _ -> List.iter (fun { routes; _ } -> Routes.iter f routes)) log.audiences

(* What goes wrong here goes wrong again where the stream reads it, which has to say so. *)
let lets_pass event ~unknown (ear : ear) = match Change_stages.can_pass ear.stages ~unknown event with is -> is | exception Refused.Refused _ -> true

let find log e { options; routes } f =
  match Option.map (fun options -> Change_event.of_entry options ~about:Database ~db:log.db log.engine e) options with
  | None | (exception Refused.Refused _) -> Routes.iter f routes
  | Some events ->
    let ask ({ fields; lacks; _ } : Change_event.t) =
      let event = Codec.decode (Codec.assemble fields) in
      match lacks with
      | None -> Routes.find routes [ event ] (fun ear -> if lets_pass event ~unknown:[] ear then f ear)
      (* those who ask for what is not known are not found by it *)
      | Some { unknown; _ } -> Routes.iter (fun ear -> if lets_pass event ~unknown ear then f ear) routes
    in
    List.iter ask events

(* Who has to hear of an entry. What happens to a collection as such, or to all of them, is rare enough to tell everybody. *)
let find_out log (e : Oplog.entry) =
  let add ear = Queue.add (ear, { first = e.lsn; last = { lsn = e.lsn; time = e.time } }) log.news in
  match e.what with
  | Command _ -> everybody log add
  | Measured _ -> () (* a stream cannot be about a time series *)
  | Inserted _ | Replaced _ | Changed _ | Deleted -> List.iter (fun audience -> find log e audience add) (audiences log (Some e.ns) @ audiences log None)

(* ---- reading for all of them ----------------------------------------------------------------------------------- *)

let at_once = 64
let most_bytes = 1024 * 1024
let most_news = 10_000

(* A transaction can have written millions: before there is too much to tell, some of it has to be told. *)
let rec read_on log (last : Oplog.place) =
  if log.reached.lsn < last.lsn && Queue.length log.news < most_news then begin
    (match Engine.oplog_read log.engine ~after:log.reached.lsn ~upto:last ~bytes:most_bytes at_once with
     | Some (entries, upto) ->
       List.iter (find_out log) entries;
       log.reached <- upto
     | None ->
       (* it is not kept any more, which everybody finds out when he reads it *)
       let first = log.reached.lsn + 1 in
       everybody log (fun ear -> Queue.add (ear, { first; last }) log.news);
       log.reached <- last);
    Eio.Fiber.yield ();
    read_on log last
  end

(* one at a time, and for those who come meanwhile most of it is done then *)
let read_until log (last : Oplog.place) =
  if log.reached.lsn < last.lsn then begin
    Eio.Mutex.lock log.turn;
    Fun.protect (fun () -> Turns.alone (fun () -> read_on log last)) ~finally:(fun () -> Eio.Mutex.unlock log.turn)
  end

(* Nobody goes on into the middle of a part before he is told of it. *)
let rec tell_until log (saved : Oplog.place) =
  match Queue.peek_opt log.news with
  | Some (_, { last; _ }) when last.lsn <= saved.lsn -> tell (Queue.pop log.news); tell_until log saved
  | Some (_, { first; _ }) -> if log.at.lsn < saved.lsn && saved.lsn < first then log.at <- saved
  | None -> log.at <- log.reached

(* what the disk has by now *)
let take_saved log =
  let saved = Engine.oplog_saved log.engine in
  let rec go () =
    read_until log saved;
    tell_until log saved;
    if log.reached.lsn < saved.lsn then go ()
  in
  go ()

(* All that was written, or until that time at least. The disk need not hurry if it is for nobody. *)
let rec catch_up log ~until =
  let last = Engine.oplog_last log.engine in
  read_until log last;
  take_saved log;
  if log.at.lsn < last.lsn && log.at.time < until then begin
    Option.iter (fun (_, first) -> ignore (Engine.oplog_saved log.engine ~least:first.last); take_saved log) (Queue.peek_opt log.news);
    catch_up log ~until
  end

(* What is wrong everybody finds out by himself, and can say so. *)
let watch log =
  let rec go () =
    match Engine.await log.engine ~seconds:infinity (fun () -> catch_up log ~until:max_int; None) with
    | None | Some () -> go ()
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception _ -> everybody log (fun ear -> Bell.ring ear.bell); Eio_unix.sleep 1.; go ()
  in
  Eio.Fiber.first go (fun () -> Eio.Promise.await log.deserted)

(* ---- coming and going --------------------------------------------------------------------------------------------- *)

let join all ~collection options stages = { all; collection; options; stages; bell = Bell.make (); places = [] }
let await l ~seconds look = Bell.wait l.bell ~seconds look

let log_of t ~db engine =
  match Hashtbl.find_opt t.logs db with
  | Some log when log.engine == engine -> log
  | _ ->
    let at = Engine.oplog_last engine and deserted, desert = Eio.Promise.create () in
    let log = { db; engine; audiences = Hashtbl.create 8; turn = Eio.Mutex.create (); news = Queue.create (); reached = at; at; deserted; desert } in
    Hashtbl.replace t.logs db log;
    Turns.alone (fun () -> Eio.Fiber.fork_daemon ~sw:t.sw (fun () -> watch log; `Stop_daemon));
    log

let audience_of log collection options =
  let there = audiences log collection in
  match List.find_opt (fun (audience : audience) -> audience.options = options) there with
  | Some audience -> audience
  | None ->
    let audience = { options; routes = Routes.create () } in
    Hashtbl.replace log.audiences collection (audience :: there);
    audience

let leave_one { all; collection; _ } { log; audience; route } =
  Routes.remove audience.routes route;
  if Routes.is_empty audience.routes then begin
    match List.filter (fun other -> other != audience) (audiences log collection) with
    | [] -> Hashtbl.remove log.audiences collection
    | rest -> Hashtbl.replace log.audiences collection rest
  end;
  if Hashtbl.length log.audiences = 0 then begin
    ignore (Eio.Promise.try_resolve log.desert ());
    match Hashtbl.find_opt all.logs log.db with Some known when known == log -> Hashtbl.remove all.logs log.db | _ -> ()
  end

let leave l = List.iter (leave_one l) l.places; l.places <- []

(* ---- reading what was told ----------------------------------------------------------------------------------------- *)

let rec next_part ear ~after =
  match Queue.peek_opt ear.told with
  | Some part when part.last.lsn <= after ->
    ignore (Queue.pop ear.told);
    if Queue.is_empty ear.told then ear.newest <- None;
    next_part ear ~after
  | next -> next

let earlier (a : Oplog.place) (b : Oplog.place) = if a.lsn <= b.lsn then a else b

(* This waits for the disk only if another log has something that is later than what is not told yet. *)
let last log ear ~after ~until =
  let has_something = after < ear.since.lsn || Option.is_some (next_part ear ~after) in
  if not has_something then take_saved log;
  if log.at.time < until then catch_up log ~until;
  log.at

let read log ear ~of_ ~after ~upto ~bytes most =
  let look ~after ~upto = Engine.oplog_read log.engine ~after ~upto ?of_ ~bytes most in
  if after < ear.since.lsn then look ~after ~upto:(earlier upto ear.since)
  else
    match next_part ear ~after with
    | Some part when part.first <= upto.lsn -> look ~after:(max after (part.first - 1)) ~upto:(earlier upto part.last)
    | _ -> Some ([], upto)

let hear l ~db engine ~(behind : Oplog.place) : Logs.way =
  let log = log_of l.all ~db engine in
  let ear = { stages = l.stages; bell = l.bell; since = log.reached; told = Queue.create (); newest = None } in
  let selector = Change_stages.selector l.stages in
  let audience = audience_of log l.collection (if Matcher.is_all selector then None else Some l.options) in
  l.places <- { log; audience; route = Routes.add audience.routes selector ear } :: l.places;
  if behind.lsn < ear.since.lsn then ignore (Engine.oplog_saved engine ~least:ear.since);
  (* some of the names that one can ask for no collection can have *)
  let of_ = Option.bind l.collection (fun name -> match Engine.collection engine name with c -> Some c | exception Refused.Refused _ -> None) in
  { last = last log ear; read = read log ear ~of_ }
