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

let joined known databases source =
  let is_new (db, _) = not (List.exists (fun source -> source.db = db) known) in
  known @ List.map (fun (db, engine) -> source db engine) (List.filter is_new databases)

(* What was read of a log and is not told yet. At first no more than was asked for, and then more, for it was not what is looked for.
   What others write meanwhile is for the next time: they can be faster than this is. *)
type reading = {
  source : source;
  bytes : int;
  last : Oplog.place;
  mutable at_once : int;
  mutable entries : Oplog.entry list;
  mutable upto : Oplog.place;
}

type t = { readings : reading list; now : Clock.time; settled : Clock.time }

let least_bytes = 1024 * 1024
let most_bytes = 16 * 1024 * 1024
let most_at_once = 1000

let settled_of sources ~now =
  match sources with
  | [] | [ _ ] -> max_int
  | several -> List.fold_left (fun time source -> min time (Engine.oplog_settled source.engine ~now)) max_int several

let read ?(now = Clock.now ()) ~docs sources =
  let among = max 1 (List.length sources) and settled = settled_of sources ~now in
  let until = if among = 1 then Clock.none else settled in
  let begin_ source =
    { source; bytes = max least_bytes (most_bytes / among); last = source.way.last ~after:source.at.lsn ~until;
      at_once = 1 + (min docs most_at_once / among); entries = []; upto = source.at }
  in
  { readings = List.map begin_ sources; now; settled }

let settled t = t.settled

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

let earliest ~pace t =
  let earlier best r =
    match (first ~pace r, best) with
    | None, best -> best
    | Some e, _ when e.time > t.settled -> best
    | Some e, Some (_, (b : Oplog.entry)) when b.time <= e.time -> best
    | Some e, _ -> Some (r, e)
  in
  List.fold_left earlier None t.readings

let peek ?(pace = ignore) t = Option.map (fun (r, e) -> (r.source, e)) (earliest ~pace t)

let next ?(pace = ignore) t =
  let take (r, (e : Oplog.entry)) =
    r.entries <- List.tl r.entries;
    r.source.at <- { lsn = e.lsn; time = e.time };
    (r.source, e)
  in
  Option.map take (earliest ~pace t)
