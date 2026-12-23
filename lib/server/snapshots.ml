open Burrow
open Query

type held = {
  engine : Engine.t;
  tx : Engine.session;
  since : Clock.time; (* the last write in it *)
  mutable until : Clock.time; (* when it was last seen that nothing more had been written *)
  taken : float;
  mutable used : float;
  mutable readers : int;
  mutable over : bool;
}

type state = { time : Clock.time; held : held option }
type t = { mutable all : held list }

let none () = { all = [] }
let time state = state.time
let engine state = Option.map (fun h -> h.engine) state.held
let tx state = Option.map (fun h -> h.tx) state.held

(* ---- how long one lasts ---------------------------------------------------------------------------------- *)

let too_old time =
  let seconds, number = Clock.parts time in
  Refused.refuse 239 "Read timestamp Timestamp(%d, %d) is older than the oldest available timestamp." seconds number

(* who is reading comes to an end first *)
let close h = if h.over && h.readers = 0 then Engine.abort_txn h.engine h.tx

let give_up t h =
  if not h.over then begin
    h.over <- true;
    t.all <- List.filter (( != ) h) t.all;
    close h
  end

let reading t state f =
  match state.held with
  | None -> f ()
  | Some h when h.over -> too_old state.time
  | Some h ->
    h.readers <- h.readers + 1;
    let end_ () =
      h.readers <- h.readers - 1;
      h.used <- Unix.gettimeofday ();
      close h
    in
    (match f () with
     | v -> end_ (); v
     (* it cannot be read any more, since a collection or an index has come or gone *)
     | exception (Refused.Refused (246, _) as e) -> give_up t h; end_ (); raise e
     | exception e -> end_ (); raise e)

let idle = 60.
let longest = 300.

let expire t ~in_use =
  let now = Unix.gettimeofday () in
  let is_in_use h = h.readers > 0 || List.exists (fun state -> match state.held with Some h' -> h' == h | None -> false) in_use in
  let ended h = now -. h.taken > longest || (now -. h.used > idle && not (is_in_use h)) in
  List.iter (give_up t) (List.filter ended t.all)

let end_all t = List.iter (give_up t) t.all

(* ---- taking one -------------------------------------------------------------------------------------------- *)

(* Each has a place among the readers of its database, of which there are not many. *)
let most = 200

let make_room t =
  if List.length t.all >= most then
    give_up t (List.fold_left (fun oldest h -> if h.used < oldest.used then h else oldest) (List.hd t.all) t.all)

(* the same one for all, as long as nothing is written *)
let latest t engine =
  let tx = Engine.begin_txn ~snapshot:true engine in
  match List.find_opt (fun h -> h.engine == engine && Engine.moment h.tx = Engine.moment tx) t.all with
  | Some h -> Engine.abort_txn engine tx; h
  | None -> (
    match (Engine.oplog_last ~tx engine).time with
    | exception e -> Engine.abort_txn engine tx; raise e
    | since ->
      make_room t;
      let now = Unix.gettimeofday () in
      let h = { engine; tx; since; until = since; taken = now; used = now; readers = 0; over = false } in
      t.all <- h :: t.all;
      h)

let of_ h time =
  h.until <- max h.until time;
  { time; held = Some h }

let at t engine time =
  match List.find_opt (fun h -> h.engine == engine && h.since <= time && time <= h.until) t.all with
  | Some h -> of_ h time
  | None ->
    Engine.settle engine time;
    let h = latest t engine in
    if h.since > time then too_old time else of_ h time

let check_time name time ~now =
  if time = Clock.none then Refused.refuse 72 "%s cannot be a null timestamp" name;
  if time > now then begin
    let s, n = Clock.parts time and seconds, number = Clock.parts now in
    Refused.refuse 72
      "readConcern %s value must not be greater than the current clusterTime. Requested clusterTime: { ts: Timestamp(%d, %d) }; current clusterTime: { ts: Timestamp(%d, %d) }"
      name s n seconds number
  end

let take t engine wanted =
  let now = Clock.now () in
  Option.iter (check_time "atClusterTime" ~now) wanted;
  match (engine, wanted) with
  | None, _ -> { time = Option.value ~default:now wanted; held = None }
  | Some e, _ when Engine.log e = None -> Refused.refuse 123 "node needs to be a replica set member to use read concern"
  | Some e, None -> let h = latest t e in of_ h (Engine.time e h.tx)
  | Some e, Some time -> at t e time
