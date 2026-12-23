(* [now] is the document some time after the change, unless it is gone by then *)
type event = { at : Client.time; what : [ `Inserted | `Updated | `Removed ]; id : Bson.t; now : Bson.t option }

type news =
  | Changes of event list
  | Again of Client.time  (** it is not known what changed until then: read again *)

type feed = {
  fan : news Fanout.t;
  mutable watched : bool; (* the open stream has it *)
  mutable unused : float; (* since when nobody observes it *)
  mutable written : Client.time; (* when this program last wrote to it *)
  mutable heard : Client.time; (* the last change that came *)
  mutable fences : fence list;
}

and fence = { until : Client.time; round : int; run : unit -> unit }

type t = {
  client : Client.t;
  db : string;
  lock : Mutex.t;
  feeds : (string, feed) Hashtbl.t;
  mutable waiting : (unit, exn) result Eio.Promise.u list; (* for a stream with their collection *)
  mutable round : int; (* how often the stream was asked *)
  bell : unit Eio.Stream.t; (* rings when somebody waits *)
  mutable exact : bool; (* the server reads as of a given time *)
}

let locked t f = Mutex.protect t.lock f

(* ---- the stream ------------------------------------------------------------------------------------- *)

(* How long the server waits for a change before it answers that there is none, in ms. *)
let patience = 1000

(* Before something that failed is tried again, in s. *)
let pause = 0.5

(* A collection nobody observes any more stays in the stream for a while, for opening it anew has a price too. *)
let keep = 60.

let str s = Bson.String s

(* without what no observer looks at, the list of changed fields above all *)
let stages names : Bson.t list =
  [ Document [ ("$match", Document [ ("ns.coll", Document [ ("$in", Array (List.map str names)) ]) ]) ];
    Document [ ("$project", Document (List.map (fun f -> (f, Bson.Int 1)) [ "operationType"; "ns"; "documentKey"; "fullDocument"; "clusterTime" ])) ] ]

let open_stream t names ~after =
  let options = ("fullDocument", str "updateLookup") :: (match after with Some token -> [ ("startAfter", token) ] | None -> []) in
  Client.ask_there (Client.any t.client) News ~db:t.db
    [ ("aggregate", Int 1); ("pipeline", Array (Document [ ("$changeStream", Document options) ] :: stages names)); ("cursor", Document []);
      ("readConcern", Document [ ("level", str "majority") ]) ]

let event d ~at =
  let now = match Bson.get d "fullDocument" with Some (Document _ as doc) -> Some doc | _ -> None in
  let event what = Option.map (fun id -> { at; what; id; now }) (Option.bind (Bson.get d "documentKey") (fun key -> Bson.get key "_id")) in
  match Bson.get_string d "operationType" with
  | Some "insert" -> event `Inserted
  | Some ("update" | "replace") -> event `Updated
  | Some "delete" -> event `Removed
  | _ -> None

let publish t name news =
  match locked t (fun () -> Hashtbl.find_opt t.feeds name) with
  | None -> ignore
  | Some feed -> Fanout.enqueue feed.fan news; fun () -> Fanout.pump feed.fan

(* one batch of the stream, to each collection its part, in order *)
let deliver t ~sw docs =
  let parts = Hashtbl.create 8 in
  List.iter
    (fun d ->
      let name = Option.value ~default:"" (Option.bind (Bson.get d "ns") (fun ns -> Bson.get_string ns "coll")) and at = Client.stamp d "clusterTime" in
      let _, events, known = Option.value ~default:(at, [], true) (Hashtbl.find_opt parts name) in
      Hashtbl.replace parts name (match event d ~at with Some e -> (at, e :: events, known) | None -> (at, events, false)))
    docs;
  Hashtbl.iter
    (fun name (last, events, known) ->
      let pump = publish t name (if known then Changes (List.rev events) else Again last) in
      (* one collection with a slow query does not hold up the others *)
      Eio.Fiber.fork ~sw pump)
    parts;
  Hashtbl.fold (fun name (last, _, _) all -> (name, last) :: all) parts []

let hear feed at = feed.heard <- max at feed.heard

(* Those that waited for a change that is there now, or for one that never comes: the server was asked after that write and says
   that there is nothing. *)
let open_fences t heard ~empty ~asked =
  let due =
    locked t (fun () ->
        List.iter (fun (name, at) -> Option.iter (fun feed -> hear feed at) (Hashtbl.find_opt t.feeds name)) heard;
        Hashtbl.fold
          (fun _ feed due ->
            if feed.fences = [] then due
            else begin
              let ready, rest = List.partition (fun f -> f.until <= feed.heard || (empty && f.round < asked)) feed.fences in
              feed.fences <- rest;
              List.map (fun f -> (feed, f.run)) (List.rev ready) @ due
            end)
          t.feeds [])
  in
  List.iter (fun (feed, run) -> Fanout.on_drained feed.fan run) due

(* The stream begins only now, so all is read again. *)
let all_again t ~now =
  let names = locked t (fun () -> Hashtbl.fold (fun name feed all -> hear feed now; name :: all) t.feeds []) in
  Eio.Fiber.List.iter (fun name -> publish t name (Again now) ()) names

let forget_unused t =
  let now = Unix.gettimeofday () in
  locked t (fun () ->
      let old = Hashtbl.fold (fun name f old -> if Fanout.count f.fan = 0 && f.unused +. keep < now then name :: old else old) t.feeds [] in
      List.iter (Hashtbl.remove t.feeds) old;
      old <> [])

(* Where the stream has come to. A place from where it did not get on is not a good one to begin at. *)
type place = { mutable token : Bson.t option; mutable moved : bool }

let move place answer =
  let token = Option.bind (Bson.get answer "cursor") (fun c -> Bson.get c "postBatchResumeToken") in
  if token <> None && token <> place.token then begin
    place.token <- token;
    place.moved <- true
  end

(* Reads until there are more collections to watch, or fewer. *)
let follow t ~sw place first =
  let rec go name ~asked (answer, rest) =
    let id, docs, coll = Client.cursor answer name in
    let heard = deliver t ~sw docs in
    move place answer;
    open_fences t heard ~empty:(docs = []) ~asked;
    Option.iter (more id coll) rest
  and more id coll rest =
    let asked = locked t (fun () -> t.round <- t.round + 1; t.round) in
    let command = [ ("getMore", Bson.Int64 id); ("collection", str coll); ("maxTimeMS", Int patience) ] in
    if forget_unused t then Client.leave rest
    else
      match Eio.Fiber.first (fun () -> Some (Client.ask_there rest News ~db:t.db command)) (fun () -> Eio.Stream.take t.bell; None) with
      | Some next -> go "nextBatch" ~asked next
      | None -> ()
  in
  go "firstBatch" ~asked:0 first

let tell waiting result = List.iter (fun u -> Eio.Promise.resolve u result) waiting

let rec run t ~sw place =
  let names, waiting =
    locked t (fun () ->
        let waiting = t.waiting in
        t.waiting <- [];
        while Eio.Stream.take_nonblocking t.bell <> None do () done;
        (Hashtbl.fold (fun name _ all -> name :: all) t.feeds [], waiting))
  in
  let opened () =
    locked t (fun () -> List.iter (fun n -> Option.iter (fun f -> f.watched <- true) (Hashtbl.find_opt t.feeds n)) names);
    tell waiting (Ok ())
  in
  if names = [] then begin
    opened ();
    place.token <- None;
    Eio.Stream.take t.bell
  end
  else begin
    let resumed = place.token <> None in
    match open_stream t names ~after:place.token with
    | (answer, _) as first -> (
      opened ();
      if not resumed then all_again t ~now:(Client.stamp answer "operationTime");
      try follow t ~sw place first with
      | Client.Unreachable _ -> ()
      | Query.Refused.Refused _ -> if place.moved then place.moved <- false else place.token <- None)
    | exception Query.Refused.Refused _ when resumed ->
      (* the server does not remember that far back *)
      place.token <- None;
      locked t (fun () -> t.waiting <- waiting @ t.waiting)
    | exception ((Client.Unreachable _ | Query.Refused.Refused _) as e) ->
      tell waiting (Error e);
      Eio_unix.sleep pause
  end;
  run t ~sw place

let create ~sw client ~db =
  let t =
    { client; db; lock = Mutex.create (); feeds = Hashtbl.create 16; waiting = []; round = 0; bell = Eio.Stream.create max_int; exact = true }
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> Eio.Switch.run ~name:"live" (fun sw -> run t ~sw { token = None; moved = false }));
  t

(* ---- observers ----------------------------------------------------------------------------------------- *)

(* From any domain. *)
let feed t name =
  let feed, opened =
    locked t (fun () ->
        let feed =
          match Hashtbl.find_opt t.feeds name with
          | Some f -> f
          | None ->
            let f = { fan = Fanout.create (); watched = false; unused = 0.; written = Client.never; heard = Client.never; fences = [] } in
            Hashtbl.replace t.feeds name f;
            f
        in
        feed.unused <- Unix.gettimeofday ();
        if feed.watched then (feed, None)
        else begin
          let opened, u = Eio.Promise.create () in
          t.waiting <- u :: t.waiting;
          Eio.Stream.add t.bell ();
          (feed, Some opened)
        end)
  in
  match Option.map Eio.Promise.await opened with
  | None | Some (Ok ()) -> feed
  | Some (Error e) ->
    locked t (fun () -> if not feed.watched then Hashtbl.remove t.feeds name);
    raise e

(* What was committed until that time and nothing later: so what a change stream tells of is in it, or not, by its time. Nor can it
   be rolled back when another server takes over. One that does not read like this, such as ours, reads what there is by now. *)
let rec documents t command ~at =
  let concern level field = [ ("readConcern", Bson.Document [ ("level", str level); (field, Client.timestamp at) ]) ] in
  let find concern = Client.all (Client.any t.client) Read ~db:t.db (command @ concern) in
  if at = Client.never then find []
  else if not t.exact then find (concern "majority" "afterClusterTime")
  else
    try find (concern "snapshot" "atClusterTime")
    with Query.Refused.Refused (72, _) ->
      t.exact <- false;
      documents t command ~at

let too_old = function Query.Refused.Refused ((239 | 246), _) -> true | _ -> false

let leave t feed sub =
  Fanout.unsubscribe feed.fan sub;
  locked t (fun () -> feed.unused <- Unix.gettimeofday ())

let observe t name q ~command ~added ~changed ~removed =
  let over = Atomic.make false in
  let unless f = if not (Atomic.get over) then f () in
  let since = ref Client.never in
  let command = command { q with Backend.fields = Document [] } in
  (* whoever observes hears of what goes wrong at first. Later nobody else knows that this one is behind, so it tries until it is not. *)
  let rec read ~first at =
    match documents t command ~at with
    | docs -> since := at; docs
    | exception e when too_old e -> read ~first (Client.time t.client)
    | exception (Client.Unreachable _ | Query.Refused.Refused _) when not (first || Atomic.get over) ->
      Eio_unix.sleep pause;
      read ~first (Client.time t.client)
  in
  let seen =
    Observer.create (Observer.query q)
      ~window:(fun () -> read ~first:false (Client.time t.client))
      ~added:(fun id d -> unless (fun () -> added id d))
      ~changed:(fun id set cleared -> unless (fun () -> changed id set cleared))
      ~removed:(fun id -> unless (fun () -> removed id))
  in
  let show ~first at = Observer.show seen (read ~first at) in
  let hear = function
    | Again at -> if at > !since then show ~first:false at
    | Changes events ->
      let since = !since in
      let follow moved e = if e.at <= since && e.at > Client.never then moved else Observer.follow seen (Query.Diff.id_to_string e.id) e.now || moved in
      if List.fold_left follow false events then show ~first:false (List.fold_left (fun last e -> max last e.at) since events)
  in
  let feed = feed t name in
  let sub = Fanout.subscribe feed.fan ~ready:false (fun news -> unless (fun () -> hear news)) in
  let stop () = if not (Atomic.exchange over true) then leave t feed sub in
  (try show ~first:true (Client.time t.client); Fanout.ready feed.fan sub with e -> stop (); raise e);
  { Backend.stop }

let watch t name f =
  let feed = feed t name in
  let since = Client.time t.client in
  let tell e =
    match (e.what, e.now) with
    | `Inserted, Some d -> f (Backend.Inserted d)
    | `Updated, Some d -> f (Updated d)
    | `Removed, _ -> f (Removed e.id)
    | (`Inserted | `Updated), None -> () (* that it is gone comes next *)
  in
  let hear = function
    | Again at -> if at > since then f Unknown
    | Changes events -> List.iter (fun e -> if e.at > since || e.at = Client.never then tell e) events
  in
  let sub = Fanout.subscribe feed.fan ~ready:true hear in
  { Backend.stop = (fun () -> leave t feed sub) }

let wrote t name ~at = locked t (fun () -> Option.iter (fun feed -> feed.written <- max at feed.written) (Hashtbl.find_opt t.feeds name))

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
