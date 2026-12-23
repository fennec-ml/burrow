open Burrow
open Query

type way = {
  last : after:int -> until:Clock.time -> Oplog.place;
  read : after:int -> upto:Oplog.place -> bytes:int -> int -> (Oplog.entry list * Oplog.place) option;
}

type source = { db : string; engine : Engine.t; way : way; mutable at : Oplog.place }

let whole ~at db engine =
  let last ~after:_ ~until:_ = Engine.oplog_last engine and read ~after ~upto ~bytes most = Engine.oplog_read engine ~after ~upto ~bytes most in
  { db; engine; way = { last; read }; at = at engine }

(* Both are in the order of their names. *)
let rec joined known databases source =
  match (known, databases) with
  | _, [] -> known
  | one :: rest, (db, _) :: others when one.db = db -> one :: joined rest others source
  | one :: rest, (db, _) :: _ when one.db < db -> one :: joined rest databases source
  | _, (db, engine) :: others -> let one = source db engine in one :: joined known others source

(* What was read of a log and is not told yet. At first no more than was asked for, and then more, for it was not what is looked for.
   What others write meanwhile is for the next time: they can be faster than this is. *)
type reading = {
  source : source;
  bytes : int;
  mutable last : Oplog.place;
  mutable known : Clock.time; (* until then nothing is missing behind the last *)
  mutable at_once : int;
  mutable entries : Oplog.entry list;
  mutable upto : Oplog.place;
}

type t = { readings : reading list; now : Clock.time (* what is later is for the next time, too *) }

let least_bytes = 1024 * 1024
let most_bytes = 16 * 1024 * 1024
let most_at_once = 1000

let read ?(now = Clock.now ()) ~docs sources =
  let among = max 1 (List.length sources) in
  let begin_ source =
    let last = source.way.last ~after:source.at.lsn ~until:Clock.none in
    { source; bytes = max least_bytes (most_bytes / among); last; known = last.time; at_once = 1 + (min docs most_at_once / among);
      entries = []; upto = source.at }
  in
  let readings = List.map begin_ sources in
  (* what is there was written by now, also if the clock has been set back *)
  { readings; now = List.fold_left (fun now { last; _ } -> max now last.time) now readings }

let told t =
  let known { source = { engine; at; _ }; _ } = Engine.oplog_known engine ~upto:at ~now:t.now in
  match List.map known t.readings with [] -> Clock.none | first :: rest -> List.fold_left min first rest

let latest t = List.fold_left (fun latest { source; _ } -> max latest source.at.time) Clock.none t.readings

let left_behind (at : Oplog.place) =
  Refused.refuse 136
    "Executor error during getMore :: caused by :: CollectionScan died due to failure to restore tailable cursor position. Last seen record id: RecordId(%d)" at.time

(* the next entry of one, or none if all that is there has been read *)
let rec first ~pace r =
  match r.entries with
  | e :: _ -> Some e
  | [] -> (
    pace ();
    r.source.at <- r.upto;
    match r.source.way.read ~after:r.upto.lsn ~upto:r.last ~bytes:r.bytes r.at_once with
    | None -> left_behind r.upto
    | Some (_, upto) when upto.lsn <= r.upto.lsn -> None
    | Some (entries, upto) ->
      r.at_once <- min most_at_once (4 * r.at_once);
      r.entries <- entries;
      r.upto <- upto;
      first ~pace r)

(* Nothing is missing until that time from here on. What is earlier can wait for the disk still, or be in the middle of being written. *)
let wait_for t r time =
  r.known <- Engine.oplog_known r.source.engine ~upto:r.last ~now:t.now;
  if r.known < time then begin
    Engine.settle r.source.engine time;
    r.last <- r.source.way.last ~after:r.upto.lsn ~until:time;
    r.known <- max time r.last.time
  end

(* The earliest of all, before which none of the others has anything, be it that this is seen only now. *)
let rec earliest ~pace t =
  let earlier best r =
    match (first ~pace r, best) with
    | None, best -> best
    | Some e, _ when e.time > t.now -> best
    | Some e, Some (_, (b : Oplog.entry)) when b.time <= e.time -> best
    | Some e, _ -> Some (r, e)
  in
  match List.fold_left earlier None t.readings with
  | None -> None
  | Some (_, { time; _ }) as found -> (
    match List.filter (fun r -> List.is_empty r.entries && r.known < time) t.readings with
    | [] -> found
    | unknown -> List.iter (fun r -> wait_for t r time) unknown; earliest ~pace t)

let peek ?(pace = ignore) t = Option.map (fun (r, e) -> (r.source, e)) (earliest ~pace t)

let next ?(pace = ignore) t =
  let take (r, (e : Oplog.entry)) =
    r.entries <- List.tl r.entries;
    r.source.at <- { lsn = e.lsn; time = e.time };
    (r.source, e)
  in
  Option.map take (earliest ~pace t)
