type feed = {
  live : Live.t;
  mutable collation : Query.Collation.t option option; (* the default one of the collection, once it was asked for *)
  mutable watched : bool; (* the open stream has it *)
  mutable unused : float; (* since when nobody observes it *)
  mutable written : Client.time; (* when this program last wrote to it *)
  mutable fences : (Client.time * (unit -> unit)) list; (* the latest first *)
}

type t = {
  client : Client.t;
  db : string;
  lock : Mutex.t;
  feeds : (string, feed) Hashtbl.t;
  mutable waiting : (feed * (unit, exn) result Eio.Promise.u) list; (* for a stream with it *)
  bell : Eio.Condition.t; (* rings when somebody does *)
  mutable heard : Client.time; (* all until then has been told *)
  mutable exact : bool; (* the server reads the state of a moment ago *)
}

let locked t f = Mutex.protect t.lock f

(* ---- the stream ------------------------------------------------------------------------------------- *)

(* How long the server waits for a change before it answers that there is none, in ms. A fence behind a write that has found something and
   changed nothing opens only then. *)
let patience = 250

(* Before something that failed is tried again, in s. *)
let pause = 0.5

(* A collection nobody observes any more stays in the stream for a while, for opening it anew has a price too. *)
let keep = 60.

(* How many changes wait for an observer who takes his time. After that his queries are read again when he is done. *)
let most = 10_000

let str s = Bson.String s

(* Without what no observer looks at, the list of changed fields above all. A collection can also get the name of another. *)
let stages names : Bson.t list =
  let concerns field = Bson.Document [ (field, Document [ ("$in", Array (List.map str names)) ]) ] in
  let fields = [ "operationType"; "ns"; "to"; "documentKey"; "fullDocument"; "clusterTime"; "txnNumber" ] in
  [ Document [ ("$match", Document [ ("$or", Array [ concerns "ns.coll"; concerns "to.coll" ]) ]) ];
    Document [ ("$project", Document (List.map (fun f -> (f, Bson.Int 1)) fields)) ] ]

let open_stream t names ~after =
  let options = ("fullDocument", str "updateLookup") :: (match after with Some token -> [ ("startAfter", token) ] | None -> []) in
  Client.ask_there (Client.any t.client) News ~db:t.db
    [ ("aggregate", Int 1); ("pipeline", Array (Document [ ("$changeStream", Document options) ] :: stages names)); ("cursor", Document []);
      ("readConcern", Document [ ("level", str "majority") ]) ]

let time_of event = Client.stamp event "clusterTime"

(* What it means for the collection, if anything: when a document is gone by the time it is looked up, that is what comes next. *)
let news event ~at =
  let id = Option.bind (Bson.get event "documentKey") (fun key -> Bson.get key "_id") in
  let written is_new after = Option.map (fun id -> Live.Written (at, [ { id; place = Observer.nowhere; is_new; before = None; after } ])) id in
  match (Bson.get_string event "operationType", Bson.get event "fullDocument") with
  | Some "insert", (Some (Document _) as doc) -> written true doc
  | Some ("update" | "replace"), (Some (Document _) as doc) -> written false doc
  | Some ("insert" | "update" | "replace"), _ -> None
  | Some "delete", _ -> written false None
  | _ -> Some (Again at)

let feeds_of t event =
  let name field = Option.bind (Bson.get event field) (fun ns -> Bson.get_string ns "coll") in
  List.filter_map (Hashtbl.find_opt t.feeds) (List.filter_map name [ "ns"; "to" ])

(* What was dropped can come again with another collation. *)
let enqueue feed (news : Live.news) =
  let at = match news with Again at -> feed.collation <- None; at | Written (at, _) -> at in
  Fanout.enqueue_or (Live.fan feed.live) ~most ~instead:(Live.Again at) news

(* One collection with a slow query does not hold up the others. *)
let pump ~sw feeds = List.iter (fun feed -> Eio.Fiber.fork ~sw (fun () -> Fanout.pump (Live.fan feed.live))) feeds

(* The changes of a transaction have one time, and are told at once: nobody sees half of it. *)
let deliver t ~sw events =
  let all = ref [] in
  let add news feed =
    match (List.assq_opt feed !all, (news : Live.news)) with
    | Some ({ contents = Live.Written (at, before) :: earlier } as told), Written (now, writes) when at = now -> told := Written (at, writes @ before) :: earlier
    | Some told, _ -> told := news :: !told
    | None, _ -> all := (feed, ref [ news ]) :: !all
  in
  let find event = Option.iter (fun news -> List.iter (add news) (feeds_of t event)) (news event ~at:(time_of event)) in
  let in_order : Live.news -> Live.news = function Written (at, writes) -> Written (at, List.rev writes) | Again _ as news -> news in
  let tell (feed, told) = List.iter (enqueue feed) (List.rev_map in_order !told); feed in
  pump ~sw (locked t (fun () -> List.iter find events; List.map tell !all))

(* The stream begins only now, so all is read again. *)
let all_again t ~sw ~at =
  pump ~sw
    (locked t (fun () ->
         let feeds = Hashtbl.fold (fun _ feed all -> feed :: all) t.feeds [] in
         List.iter (fun feed -> enqueue feed (Live.Again at)) feeds;
         feeds))

let come_to t ~sw at =
  let due =
    locked t (fun () ->
        t.heard <- max t.heard at;
        let open_fences feed due =
          let rest, ready = List.partition (fun (until, _) -> until > t.heard) feed.fences in
          feed.fences <- rest;
          List.rev_map (fun (_, run) -> (feed, run)) ready @ due
        in
        Hashtbl.fold (fun _ feed due -> if List.is_empty feed.fences then due else open_fences feed due) t.feeds [])
  in
  (* what they do is not the stream's business, however long it takes and if it fails *)
  List.iter (fun (feed, run) -> Eio.Fiber.fork ~sw (fun () -> Fanout.on_drained (Live.fan feed.live) (Hearer.contained run))) due

let forget_unused t =
  let now = Unix.gettimeofday () in
  locked t (fun () ->
      let old = Hashtbl.fold (fun name f old -> if Fanout.count (Live.fan f.live) = 0 && f.unused +. keep < now then name :: old else old) t.feeds [] in
      List.iter (Hashtbl.remove t.feeds) old;
      old <> [])

let is_wanted t = locked t (fun () -> not (List.is_empty t.waiting))
let until_wanted t = Eio.Condition.loop_no_mutex t.bell (fun () -> if is_wanted t then Some () else None)

(* Where the stream has come to. A place from where it did not get on is not a good one to begin at. *)
type place = { mutable token : Bson.t option; mutable moved : bool }

let move place token =
  if token <> place.token then begin
    place.token <- token;
    place.moved <- true
  end

let rec last = function [] -> None | [ event ] -> Some event | _ :: events -> last events

(* All changes of a transaction have one time, as those of one command can have, and need not come in one answer. These are the ones that have to wait
   for the next one, and the others. A change that is alone does not wait: that would make it three times as late. *)
let apart events =
  let latest = Option.fold ~none:Client.never ~some:time_of (last events) in
  match List.partition (fun event -> time_of event < latest) events with
  | _, [ one ] when Bson.get one "txnNumber" = None -> (events, [])
  | parts -> parts

(* Reads until there are more collections to watch, or fewer. What was before [begins] nobody has told, but it was read. *)
let follow t ~sw place ?begins first =
  let rec go ?begins ?(held = []) name (answer, rest) =
    let id, events, coll = Client.cursor answer name in
    let token = Option.bind (Bson.get answer "cursor") (fun c -> Bson.get c "postBatchResumeToken") in
    (* If it ends with an event and not behind it, it is asked at once whether that was all. *)
    let is_all = match last events with Some event -> Bson.get event "_id" <> token | None -> true in
    let whole, held = if is_all then (held @ events, []) else apart (held @ events) in
    deliver t ~sw whole;
    (* there is no room for so many, and what they lead to can be read as well *)
    let too_many = List.compare_length_with held most > 0 in
    if too_many then all_again t ~sw ~at:(time_of (List.hd held));
    let held = if too_many then [] else held in
    let told = if List.is_empty held then token else Option.bind (last whole) (fun event -> Bson.get event "_id") in
    if told <> None then move place told;
    let at = match begins with Some at -> at | None -> Client.time_of_token token in
    come_to t ~sw (if is_all then at else at - 1);
    Option.iter (more id coll ~held ~patience:(if is_all then patience else 1)) rest
  and more id coll ~held ~patience rest =
    let command = [ ("getMore", Bson.Int64 id); ("collection", str coll); ("maxTimeMS", Int patience) ] in
    if is_wanted t || forget_unused t then Client.leave rest
    else
      (* an answer that comes at the same moment counts: its cursor is ours *)
      let combine one other = if Option.is_some one then one else other in
      Option.iter (go ~held "nextBatch")
        (Eio.Fiber.first ~combine (fun () -> Some (Client.ask_there rest News ~db:t.db command)) (fun () -> until_wanted t; None))
  in
  go ?begins "firstBatch" first

(* With the lock: who waited for these need not any more. *)
let take_waiting t feeds =
  let theirs, others = List.partition (fun (feed, _) -> List.memq feed feeds) t.waiting in
  t.waiting <- others;
  List.map snd theirs

let tell waiting result = List.iter (fun u -> Eio.Promise.resolve u result) waiting

let opened t feeds =
  tell (locked t (fun () -> List.iter (fun feed -> feed.watched <- true) feeds; take_waiting t feeds)) (Ok ())

(* A stream that was open will be again. *)
let failed_to_open t feeds e =
  let give_up () =
    Hashtbl.filter_map_inplace (fun _ feed -> if feed.watched || not (List.memq feed feeds) then Some feed else None) t.feeds;
    take_waiting t feeds
  in
  tell (locked t give_up) (Error e)

let rec run t ~sw place =
  let names, feeds = List.split (locked t (fun () -> List.of_seq (Hashtbl.to_seq t.feeds))) in
  if names = [] then begin
    place.token <- None;
    until_wanted t
  end
  else begin
    let resumed = place.token <> None in
    match open_stream t names ~after:place.token with
    | (answer, _) as first -> (
      let begins = if resumed then None else Some (Client.told answer) in
      Option.iter (fun at -> all_again t ~sw ~at) begins;
      opened t feeds;
      try follow t ~sw place ?begins first with
      | Client.Unreachable _ -> ()
      | Query.Refused.Refused _ -> if place.moved then place.moved <- false else place.token <- None)
    | exception Query.Refused.Refused _ when resumed -> place.token <- None (* the server does not remember that far back *)
    | exception ((Client.Unreachable _ | Query.Refused.Refused _) as e) ->
      failed_to_open t feeds e;
      Eio_unix.sleep pause
  end;
  run t ~sw place

let create ~sw client ~db =
  let t =
    { client; db; lock = Mutex.create (); feeds = Hashtbl.create 16; waiting = []; bell = Eio.Condition.create (); heard = Client.never; exact = true }
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> Eio.Switch.run ~name:"live" (fun sw -> run t ~sw { token = None; moved = false }));
  t

(* ---- observers ----------------------------------------------------------------------------------------- *)

(* How many queries of a collection are read at the same time, when all have to be. *)
let at_once = 16

let failed = function Client.Unreachable _ | Query.Refused.Refused _ -> Eio_unix.sleep pause; true | _ -> false

let new_feed () =
  let live = Live.create ~remember:true ~each:(Eio.Fiber.List.iter ~max_fibers:at_once (fun f -> f ())) ~failed () in
  { live; collation = None; watched = false; unused = 0.; written = Client.never; fences = [] }

(* From any domain. *)
let feed t name =
  let feed, opened =
    locked t (fun () ->
        let feed =
          match Hashtbl.find_opt t.feeds name with
          | Some f -> f
          | None -> let f = new_feed () in Hashtbl.replace t.feeds name f; f
        in
        feed.unused <- Unix.gettimeofday ();
        if feed.watched then (feed, None)
        else begin
          let opened, u = Eio.Promise.create () in
          t.waiting <- (feed, u) :: t.waiting;
          (feed, Some opened)
        end)
  in
  if Option.is_some opened then Eio.Condition.broadcast t.bell;
  match Option.map Eio.Promise.await opened with None | Some (Ok ()) -> feed | Some (Error e) -> raise e

(* With all that this program knows of. *)
let documents t command ~level ~field =
  let at = Client.time t.client in
  let concern = if at = Client.never then [] else [ ("readConcern", Bson.Document [ ("level", str level); (field, Client.timestamp at) ]) ] in
  (at, List.map (fun doc -> (Observer.nowhere, doc)) (Client.all (Client.any t.client) Read ~db:t.db (command @ concern)))

(* What was committed until that time and nothing later: so what a change stream tells of is in it, or not, by its time. Nor can it
   be rolled back when another server takes over. If that is too long ago, the refusal has told of a later one. *)
let rec read ?(again = false) t command =
  if t.exact then
    try documents t command ~level:"snapshot" ~field:"atClusterTime" with
    | Query.Refused.Refused (246, _) -> read t command (* there was no such collection, or index, until then *)
    | Query.Refused.Refused (239, _) when not again -> read ~again:true t command
    | Query.Refused.Refused ((72 | 123 | 239), _) ->
      t.exact <- false;
      read t command
  else begin
    (* One that keeps no earlier states, such as ours, reads what there is by now. The later the time that this counts from, the less is told
       again of what was in it already. *)
    ignore (Client.ask (Client.any t.client) Read ~db:t.db [ ("ping", Int 1) ]);
    documents t command ~level:"majority" ~field:"afterClusterTime"
  end

let until_stopped t feed stop () = stop (); locked t (fun () -> feed.unused <- Unix.gettimeofday ())

let said feed ~collation (q : Backend.query) =
  match (q.collation, feed.collation) with
  | (None | Some (Document [])), None -> let its = collation () in feed.collation <- Some its; Observer.said its q
  | _, its -> Observer.said (Option.join its) q

let observe t name ~collation ~command ?settled q tell =
  let feed = feed t name in
  let read asked = let command = command asked in fun () -> let at, found = read t command in (at, List.to_seq found) in
  (* others who observe the same can tell a newcomer what is there, if they have heard of what this program wrote *)
  let known at = Fanout.is_quiet (Live.fan feed.live) && feed.written <= max at t.heard in
  until_stopped t feed (Live.observe feed.live ~known ?settled ~read (said feed ~collation q) tell)

let latest t command = List.map snd (snd (read t command))

let watch t name tell =
  let feed = feed t name in
  until_stopped t feed (Live.watch feed.live ~after:(Client.time t.client) tell)

let wrote t name ~at = locked t (fun () -> Option.iter (fun feed -> feed.written <- max at feed.written) (Hashtbl.find_opt t.feeds name))

let fence t name run =
  let found =
    locked t (fun () ->
        match Hashtbl.find_opt t.feeds name with
        | Some feed when Fanout.count (Live.fan feed.live) = 0 -> `Nobody
        | Some feed when feed.written > t.heard -> feed.fences <- (feed.written, run) :: feed.fences; `Waits
        | Some feed -> `Told (Live.fan feed.live)
        | None -> `Nobody)
  in
  match found with `Waits -> () | `Told fan -> Fanout.on_drained fan run | `Nobody -> run ()
