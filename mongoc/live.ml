type event = { at : int; id : string; doc : Bson.t option }

type news =
  | Changes of event list
  | Again  (** it is not known what changed: read again *)

type feed = {
  fan : news Fanout.t;
  mutable watched : bool; (* the open stream has it *)
  mutable unused : float; (* since when nobody observes it *)
  mutable written : int; (* when this program last wrote to it *)
  mutable heard : int; (* the last change that came *)
  mutable fences : fence list;
}

and fence = { until : int; round : int; run : unit -> unit }

type t = {
  client : Client.t;
  db : string;
  lock : Mutex.t;
  feeds : (string, feed) Hashtbl.t;
  mutable waiting : (unit, exn) result Eio.Promise.u list; (* for a stream with their collection *)
  mutable cursor : (int64 * string) option; (* the open stream *)
  mutable round : int; (* how often it was asked *)
  bell : unit Eio.Stream.t; (* for when nothing is observed *)
}

let locked t f = Mutex.protect t.lock f

(* ---- the stream ------------------------------------------------------------------------------------- *)

(* How long the server waits for a change before it answers that there is none. *)
let patience = 250

(* A collection nobody observes any more stays in the stream for a while, for opening it anew has a price too. *)
let keep = 60.

let str s = Bson.String s

(* without what no observer looks at, the list of changed fields above all *)
let stages names : Bson.t list =
  [ Document [ ("$match", Document [ ("ns.coll", Document [ ("$in", Array (List.map str names)) ]) ]) ];
    Document [ ("$project", Document (List.map (fun f -> (f, Bson.Int 1)) [ "operationType"; "ns"; "documentKey"; "fullDocument"; "clusterTime" ])) ] ]

let open_stream t way names ~after =
  let options = ("fullDocument", str "updateLookup") :: (match after with Some token -> [ ("startAfter", token) ] | None -> []) in
  Client.ask way Plain ~db:t.db
    [ ("aggregate", Int 1); ("pipeline", Array (Document [ ("$changeStream", Document options) ] :: stages names)); ("cursor", Document []) ]

let event d =
  let id = Option.map Query.Diff.doc_id (Bson.get d "documentKey") in
  match (Bson.get_string d "operationType", id) with
  | Some ("insert" | "update" | "replace"), Some id ->
    (* one that is gone again has no document *)
    Some { at = Client.stamp (Option.value ~default:Bson.Null (Bson.get d "clusterTime")); id;
           doc = (match Bson.get d "fullDocument" with Some (Document _ as doc) -> Some doc | _ -> None) }
  | Some "delete", Some id -> Some { at = Client.stamp (Option.value ~default:Bson.Null (Bson.get d "clusterTime")); id; doc = None }
  | _ -> None

let publish t name news =
  match locked t (fun () -> Hashtbl.find_opt t.feeds name) with
  | None -> ignore
  | Some feed -> Fanout.enqueue feed.fan news; fun () -> Fanout.pump feed.fan

let all_again t =
  let names = locked t (fun () -> Hashtbl.fold (fun name _ all -> name :: all) t.feeds []) in
  Eio.Fiber.List.iter (fun name -> publish t name Again ()) names

(* one batch of the stream, to each collection its part, in order *)
let deliver t ~sw docs =
  let parts = Hashtbl.create 8 in
  List.iter
    (fun d ->
      let name = Option.value ~default:"" (Option.bind (Bson.get d "ns") (fun ns -> Bson.get_string ns "coll")) in
      let events, again = Option.value ~default:([], false) (Hashtbl.find_opt parts name) in
      Hashtbl.replace parts name (match event d with Some e -> (e :: events, again) | None -> (events, true)))
    docs;
  Hashtbl.iter
    (fun name (events, again) ->
      let pump = publish t name (if again then Again else Changes (List.rev events)) in
      (* one collection with a slow query does not hold up the others *)
      Eio.Fiber.fork ~sw pump)
    parts;
  parts


(* What is before the change a fence waits for, or was written before the server was asked and said that there is nothing. *)
let open_fences t parts ~empty ~asked =
  let due =
    locked t (fun () ->
        Hashtbl.fold
          (fun name feed due ->
            (match Hashtbl.find_opt parts name with Some ({ at; _ } :: _, _) -> feed.heard <- at | _ -> ());
            if feed.fences = [] then due
            else begin
              let ready, rest = List.partition (fun f -> f.until <= feed.heard || (empty && f.round < asked)) feed.fences in
              feed.fences <- rest;
              List.map (fun f -> (feed, f.run)) (List.rev ready) @ due
            end)
          t.feeds [])
  in
  List.iter (fun (feed, run) -> Fanout.on_drained feed.fan run) due

let forget_unused t =
  let now = Unix.gettimeofday () in
  locked t (fun () ->
      let old = Hashtbl.fold (fun name f old -> if Fanout.count f.fan = 0 && f.unused +. keep < now then name :: old else old) t.feeds [] in
      List.iter (Hashtbl.remove t.feeds) old;
      old <> [])

let tell waiting result = List.iter (fun u -> Eio.Promise.resolve u result) waiting

(* Reads until there are more collections to watch, or fewer. *)
let follow t ~sw way token (first : Bson.t) =
  let batch answer name =
    let id, docs, coll = Client.cursor answer name in
    Option.iter (fun c -> Option.iter (fun after -> token := Some after) (Bson.get c "postBatchResumeToken")) (Bson.get answer "cursor");
    let parts = deliver t ~sw docs in
    (id, docs = [], coll, parts)
  in
  let id, _, name, _ = batch first "firstBatch" in
  let coll = str name in
  let rec go () =
    let asked = locked t (fun () -> t.round <- t.round + 1; if t.waiting = [] then Some t.round else None) in
    match asked with
    | Some asked when not (forget_unused t) ->
      let answer = Client.ask way Plain ~db:t.db [ ("getMore", Int64 id); ("collection", coll); ("maxTimeMS", Int patience) ] in
      let next, empty, _, parts = batch answer "nextBatch" in
      open_fences t parts ~empty ~asked;
      if next <> 0L then go ()
    | _ -> ignore (Client.ask way Plain ~db:t.db [ ("killCursors", coll); ("cursors", Array [ Int64 id ]) ])
  in
  locked t (fun () -> t.cursor <- Some (id, name));
  Fun.protect ~finally:(fun () -> locked t (fun () -> t.cursor <- None)) go

let interrupted = function Query.Refused.Refused ((43 | 237 | 11601), _) -> true | _ -> false

let rec run t ~sw token =
  let names, waiting =
    locked t (fun () ->
        let waiting = t.waiting in
        t.waiting <- [];
        (Hashtbl.fold (fun name _ all -> name :: all) t.feeds [], waiting))
  in
  if names = [] then begin
    tell waiting (Ok ());
    token := None;
    Eio.Stream.take t.bell
  end
  else begin
    let opened = ref false in
    match
      Client.on_connection t.client (fun way ->
          let resumed = !token <> None in
          let first = open_stream t way names ~after:!token in
          opened := true;
          locked t (fun () -> List.iter (fun n -> Option.iter (fun f -> f.watched <- true) (Hashtbl.find_opt t.feeds n)) names);
          tell waiting (Ok ());
          (* what happened while there was no stream *)
          if not resumed then all_again t;
          follow t ~sw way token first)
    with
    | () -> ()
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception e when interrupted e -> ()
    | exception e ->
      if not !opened then tell waiting (Error e);
      token := None;
      Eio_unix.sleep 0.5
  end;
  run t ~sw token

let create ~sw client ~db =
  let t =
    { client; db; lock = Mutex.create (); feeds = Hashtbl.create 16; waiting = []; cursor = None; round = 0;
      bell = Eio.Stream.create max_int }
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> Eio.Switch.run ~name:"live" (fun sw -> run t ~sw (ref None)));
  t

(* ---- observers ----------------------------------------------------------------------------------------- *)

(* From any domain. A stream that is waiting for changes is interrupted, or this would wait as well. *)
let feed t name =
  let feed, wait =
    locked t (fun () ->
        let feed =
          match Hashtbl.find_opt t.feeds name with
          | Some f -> f
          | None ->
            let f = { fan = Fanout.create (); watched = false; unused = 0.; written = 0; heard = 0; fences = [] } in
            Hashtbl.replace t.feeds name f;
            f
        in
        feed.unused <- Unix.gettimeofday ();
        if feed.watched then (feed, None)
        else begin
          let p, u = Eio.Promise.create () in
          t.waiting <- u :: t.waiting;
          (feed, Some (p, t.cursor))
        end)
  in
  Option.iter
    (fun (opened, cursor) ->
      (match cursor with
       | None -> Eio.Stream.add t.bell ()
       | Some (id, coll) -> (
         try ignore (Client.run t.client ~db:t.db [ ("killCursors", str coll); ("cursors", Array [ Int64 id ]) ]) with
         | Query.Refused.Refused _ | Client.Unreachable _ -> ()));
      match Eio.Promise.await opened with
      | Ok () -> ()
      | Error e ->
        locked t (fun () -> if not feed.watched then Hashtbl.remove t.feeds name);
        raise e)
    wait;
  feed

let observe t name q ~find ~added ~changed ~removed =
  let over = Atomic.make false in
  let unless f = if not (Atomic.get over) then f () in
  let read () = find { q with Backend.fields = Document [] } in
  let seen =
    Observer.create (Observer.query q) ~window:read
      ~added:(fun id d -> unless (fun () -> added id d))
      ~changed:(fun id set cleared -> unless (fun () -> changed id set cleared))
      ~removed:(fun id -> unless (fun () -> removed id))
  in
  let feed = feed t name in
  (* what was written until then is in what was read, so that a document is never told of as it was before *)
  let since = ref 0 and stale = ref true in
  let show () =
    stale := true;
    let now = Client.time t.client in
    let docs = read () in
    since := now;
    stale := false;
    Observer.show seen docs
  in
  let hear news =
    unless (fun () ->
        match news with
        | Again -> show ()
        | Changes _ when !stale -> show ()
        | Changes events ->
          let moved =
            List.fold_left (fun moved e -> if e.at <= !since && e.at > 0 then moved else Observer.follow seen e.id e.doc || moved) false events
          in
          if moved then show ())
  in
  let sub = Fanout.subscribe feed.fan ~ready:false hear in
  let stop () =
    if not (Atomic.exchange over true) then begin
      Fanout.unsubscribe feed.fan sub;
      locked t (fun () -> feed.unused <- Unix.gettimeofday ())
    end
  in
  (try show (); Fanout.ready feed.fan sub with e -> stop (); raise e);
  { Backend.stop }

let wrote t name =
  let now = Client.time t.client in
  locked t (fun () -> Option.iter (fun feed -> feed.written <- now) (Hashtbl.find_opt t.feeds name))

let fence t name run =
  let feed =
    locked t (fun () ->
        match Hashtbl.find_opt t.feeds name with
        | Some feed when feed.written > feed.heard && Fanout.count feed.fan > 0 ->
          feed.fences <- { until = feed.written; round = t.round; run } :: feed.fences;
          `Waits
        | Some feed -> `Now feed.fan
        | None -> `Nobody)
  in
  match feed with `Waits -> () | `Now fan -> Fanout.on_drained fan run | `Nobody -> run ()
