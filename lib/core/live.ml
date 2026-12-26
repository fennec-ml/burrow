type written = { id : Bson.t; place : int; is_new : bool; before : Bson.t option; after : Bson.t option }
type news = Written of int * written list | Again of int

let written ?(place = Observer.nowhere) ?before ?after () =
  let id = match after with Some _ -> after | None -> before in
  { id = Option.value ~default:Bson.Null (Option.bind id (fun doc -> Bson.get doc "_id")); place; is_new = before = None; before; after }

type found = int * (int * Bson.t) Seq.t

module Numbers = Map.Make (Int)

module Ids = Hashtbl.Make (Bson)

(* The index of the texts is a part of a query with a [$text]: by another one others are found. *)
module Queries = Hashtbl.Make (struct
  type t = Backend.query * Query.Text_index.t option

  let equal ((a, by) : t) ((b, also) : t) =
    a.skip = b.skip && a.limit = b.limit && Bson.same a.selector b.selector && Bson.same a.sort b.sort && Bson.same a.fields b.fields
    && Option.equal Bson.same a.collation b.collation && Option.equal ( == ) by also

  let hash ((q, _) : t) = Bson.hash (Array [ q.selector; q.sort; q.fields; Int q.skip; Int q.limit ])
end)

type told = { at : int; moves : Observer.move list }

(* What is not later than [seen] was in what it has read itself. *)
type listener = { count : int; mutable seen : int; mutable over : bool; hearer : told Hearer.t }

(* One query, and all that observe it. What it shows is changed by one fiber at a time: by the first one that reads it, for which
   the news wait, and from then on by the one that tells the news of the collection. *)
type group = {
  number : int;
  name : Queries.key;
  text : unit -> Query.Text_index.t option;
  mutable words : Query.Text_index.t option; (* by which [query] asks a document *)
  mutable query : Observer.query;
  read : unit -> found;
  kept : bool; (* what it shows, if that cannot be told of a document alone *)
  mutable shown : Observer.shown option; (* once it is read *)
  mutable at : int; (* as of when it was read *)
  mutable behind : bool; (* it has to be read, and that has not succeeded yet *)
  mutable members : int;
  mutable listeners : listener Numbers.t;
  mutable late : (listener * Observer.shown) list; (* see [line_up] *)
  mutable news : news Hearer.t;
  mutable route : group Routes.route option;
  mutable due : written list; (* what [concerned] has found for it so far, the latest first *)
}

type t = {
  fan : news Fanout.t;
  remember : bool;
  each : (unit -> unit) list -> unit;
  failed : exn -> bool;
  lock : Mutex.t;
  groups : group Queries.t;
  routes : group Routes.t;
  holders : group list Ids.t; (* for [remember]: nothing else leads from a document that is gone to who shows it *)
  mutable tardy : group Numbers.t; (* who hear of everything: those not read yet or [behind], and those with someone [late] *)
  mutable next : int;
  mutable heard : int; (* the latest that was told of *)
  mutable sub : news Fanout.sub option;
}

let create ?(remember = false) ?(each = List.iter (fun f -> f ())) ?(failed = fun _ -> false) () =
  { fan = Fanout.create (); remember; each; failed; lock = Mutex.create (); groups = Queries.create 16; routes = Routes.create (); holders = Ids.create 16;
    tardy = Numbers.empty; next = 0; heard = min_int; sub = None }

let fan t = t.fan
let is_observed t = Fanout.count t.fan > 0
let locked t f = Mutex.protect t.lock f

(* ---- who shows a document ----------------------------------------------------------------------------- *)

let holders t id = Option.value ~default:[] (Ids.find_opt t.holders id)
let hold t g id = if not (List.memq g (holders t id)) then Ids.replace t.holders id (g :: holders t id)

let let_go t g id =
  match List.filter (( != ) g) (holders t id) with [] -> Ids.remove t.holders id | others -> Ids.replace t.holders id others

(* ---- what is asked --------------------------------------------------------------------------------------- *)

let asking (name : Backend.query) (words : Query.Text_index.t option) = Observer.plain ?text:(Option.map (fun (w : Query.Text_index.t) -> w.search) words) name

(* As long as there is none it goes on by the one that there was. *)
let other_words g = match (g.text (), g.words) with (Some now as others), Some words when now != words -> others | _ -> None
let renew g words = g.words <- Some words; g.query <- asking (fst g.name) g.words

(* ---- the news ------------------------------------------------------------------------------------------- *)

(* with the lock held *)
let settle t g = if Option.is_some g.shown && List.is_empty g.late && not g.behind then t.tardy <- Numbers.remove g.number t.tardy

let tell listeners told = if not (List.is_empty told.moves) then Numbers.iter (fun _ l -> Hearer.tell l.hearer told) listeners

(* Whoever begins to observe finds what was shown and hears of the moves, or finds what is shown now. *)
let becomes t g shown change = tell (locked t (fun () -> change (); g.shown <- Some shown; g.listeners))

let read_all g = let at, found = g.read () in (at, List.of_seq (Seq.map (Observer.row g.query) found))

let rec read_again t g =
  locked t (fun () -> g.behind <- true; t.tardy <- Numbers.add g.number g t.tardy);
  Option.iter (renew g) (other_words g);
  match read_all g with
  | exception e when g.members > 0 && t.failed e -> read_again t g
  | at, rows ->
    let was = Option.get g.shown and now = Observer.show g.query ~remember:g.kept rows in
    let change () =
      g.at <- at;
      g.behind <- false;
      settle t g;
      if t.remember then begin
        List.iter (let_go t g) (Observer.held was);
        List.iter (hold t g) (Observer.held now)
      end
    in
    becomes t g now change { at; moves = Observer.moves g.query ~was ~now }

(* One that had to read for itself may know more than the others, which hear of it later. The first change after its reading finds
   them as far as it is. From then on it hears what they do. *)
let line_up t g at =
  if not (List.is_empty g.late) then begin
    let due, now =
      locked t (fun () ->
          let due, late = List.partition (fun (l, _) -> l.seen < at) g.late in
          g.late <- late;
          settle t g;
          g.listeners <- List.fold_left (fun all (l, _) -> Numbers.add l.count l all) g.listeners due;
          (due, Option.get g.shown))
    in
    List.iter (fun (l, was) -> Hearer.tell l.hearer { at; moves = Observer.moves g.query ~was ~now }) due
  end

let step g shown { id; place; before; after; _ } = Observer.change g.query shown ~id ~place ~before ~after

(* What a commit does to a window is told when all of it is done, and not what moves in and out again meanwhile. *)
let changed g writes : Observer.change =
  let was = Option.get g.shown in
  match writes with
  | [ one ] -> step g was one
  | _ ->
    let next (shown, moves, gone) w = let c = step g shown w in (c.shown, List.rev_append c.moves moves, c.let_go @ gone) in
    let shown, moves, gone = List.fold_left next (was, [], []) writes in
    { shown;
      moves = (if Observer.is_window g.query then Observer.moves g.query ~was ~now:shown else List.rev moves);
      let_go = List.filter (fun id -> not (Observer.holds shown id)) gone }

let evaluate t g news =
  if g.behind || Option.is_some (other_words g) then read_again t g;
  match news with
  | Again at -> if at > g.at then read_again t g; line_up t g at
  | Written (at, writes) ->
    line_up t g at;
    if at > g.at then begin
      match changed g writes with
      | exception Observer.Read_again -> read_again t g
      | { shown; moves; let_go = gone } ->
        let held { id; _ } = if Observer.holds shown id then hold t g id in
        let change () = if t.remember then begin List.iter held writes; List.iter (let_go t g) gone end in
        becomes t g shown change { at; moves }
    end

(* Of a document that was written several times it counts how it was before, and what became of it. *)
let net = function
  | ([] | [ _ ]) as writes -> writes
  | writes ->
    let known = Ids.create 16 in
    let add all w =
      match Ids.find_opt known w.id with
      | Some same -> same := { w with before = !same.before }; all
      | None -> let same = ref w in Ids.replace known w.id same; same :: all
    in
    List.rev_map ( ! ) (List.fold_left add [] writes)

(* with the lock held: each group with what concerns it *)
let concerned t writes =
  let found = ref [] in
  let visit w g =
    match g.due with
    | latest :: _ when latest == w -> ()
    | due -> if List.is_empty due then found := g :: !found; g.due <- w :: due
  in
  let find ({ id; before; after; _ } as w) =
    Numbers.iter (fun _ g -> visit w g) t.tardy;
    if t.remember then List.iter (visit w) (holders t id);
    Routes.find t.routes (Option.to_list before @ Option.to_list after) (visit w)
  in
  List.iter find writes;
  let take g = let due = List.rev g.due in g.due <- []; (g, due) in
  List.map take !found

let hear t news =
  let who () =
    match news with
    | Written (at, writes) -> t.heard <- max t.heard at; List.map (fun (g, due) -> (g, Written (at, due))) (concerned t (net writes))
    | Again at -> t.heard <- max t.heard at; Queries.fold (fun _ g all -> (g, news) :: all) t.groups []
  in
  let tell (g, news) = Hearer.tell g.news news in
  match locked t who with
  | [] -> ()
  | [ one ] -> tell one
  | all -> t.each (List.map (fun one () -> tell one) all)

(* ---- observing -------------------------------------------------------------------------------------------- *)

(* With the lock held, down to [begin_with]. *)

let count t = t.next <- t.next + 1; t.next

let join t (asked : Backend.query) ~text ~read =
  let is_text = Query.Text_index.is_asked_in asked.selector in
  let text = if is_text then text else Fun.const None in
  let words = text () in
  let name = (asked, words) in
  match Queries.find_opt t.groups name with
  | Some g -> g.members <- g.members + 1; g
  | None ->
    let query = asking asked words in
    let kept = t.remember || is_text || Observer.is_window query in
    let g =
      { number = count t; name; text; words; query; read = read (Observer.wide query asked); kept;
        shown = (if kept then None else Some (Observer.show query ~remember:false [])); at = min_int; behind = false; members = 1;
        listeners = Numbers.empty; late = []; news = Hearer.create ignore; route = None; due = [] }
    in
    g.news <- Hearer.create (evaluate t g);
    if kept then t.tardy <- Numbers.add g.number g t.tardy else Hearer.ready g.news;
    g.route <- Some (Routes.add t.routes query.selector g);
    Queries.replace t.groups name g;
    if t.sub = None then t.sub <- Some (Fanout.subscribe t.fan (hear t));
    g

let leave t g l =
  if not l.over then begin
    l.over <- true;
    g.members <- g.members - 1;
    g.listeners <- Numbers.remove l.count g.listeners;
    g.late <- List.filter (fun (late, _) -> late != l) g.late;
    settle t g;
    if g.members = 0 then begin
      t.tardy <- Numbers.remove g.number t.tardy;
      Hearer.leave g.news;
      Queries.remove t.groups g.name;
      Option.iter (Routes.remove t.routes) g.route;
      if t.remember then List.iter (let_go t g) (Option.fold ~none:[] ~some:Observer.held g.shown);
      if Queries.length t.groups = 0 then begin
        Option.iter (Fanout.unsubscribe t.fan) t.sub;
        t.sub <- None;
        Ids.reset t.holders
      end
    end
  end

(* The first one to have read says what is shown. *)
let begin_with t g l ~at ~known own =
  let enter () = g.listeners <- Numbers.add l.count l g.listeners in
  match g.shown with
  | None ->
    g.shown <- Some own;
    g.at <- at;
    if t.remember then List.iter (hold t g) (Observer.held own);
    settle t g;
    enter ();
    (own, true)
  | Some shown when t.heard > at || known g.at -> enter (); (shown, false)
  | Some _ ->
    l.seen <- at;
    g.late <- (l, own) :: g.late;
    t.tardy <- Numbers.add g.number g t.tardy;
    (own, false)

let find t g l ~known ~alone =
  let others_know =
    locked t (fun () ->
        match g.shown with
        | Some shown when (not g.kept) || known g.at -> g.listeners <- Numbers.add l.count l g.listeners; if g.kept then Some shown else None
        | _ -> None)
  in
  match others_know with
  | Some shown -> List.to_seq (Observer.rows g.query shown)
  | None when g.kept ->
    let at, rows = read_all g in
    let own = Observer.show g.query ~remember:true rows in
    let shown, first = locked t (fun () -> begin_with t g l ~at ~known own) in
    if first then Hearer.ready g.news;
    List.to_seq (Observer.rows g.query shown)
  | None ->
    (* each is told before the next one is there *)
    let at, found = alone g.read () in
    l.seen <- at;
    Seq.map (Observer.row g.query) found

let observe t ?(known = fun _ -> Fanout.is_quiet t.fan) ?(text = Fun.const None) ?(settled = ignore) ?alone ~read asked tell =
  let alone read = Option.value alone ~default:read in
  let hear l (told : told) =
    if told.at > l.seen then begin
      List.iter (Hearer.contained tell) told.moves;
      Hearer.contained settled ()
    end
  in
  let g, l =
    locked t (fun () ->
        let g = join t asked ~text ~read in
        let rec l = lazy { count = count t; seen = min_int; over = false; hearer = Hearer.create (fun told -> hear (Lazy.force l) told) } in
        (g, Lazy.force l))
  in
  let stop () = Hearer.leave l.hearer; locked t (fun () -> leave t g l) in
  match Seq.iter (fun r -> tell (Observer.added r)) (find t g l ~known ~alone); settled () with
  | () -> Hearer.ready l.hearer; stop
  | exception e -> stop (); raise e

let%test_unit "what is shown and sorted by is read, and no more" =
  let asked (query : Backend.query) =
    let fields = ref Bson.Null in
    let read (q : Backend.query) = fields := q.fields; fun () -> (0, Seq.empty) in
    observe (create ()) ~read query ignore ();
    !fields
  in
  let shows what ~expected query = Hunt_unit.check_eq what ~expected:(List.map (fun name -> (name, Bson.int 1)) expected) ~got:(Bson.fields (asked query)) in
  let names = Bson.doc [ ("name", Bson.int 1); ("home.city", Bson.int 1) ] in
  shows "all of it" ~expected:[] (Backend.query ~sort:(Bson.doc [ ("n", Bson.int 1) ]) ());
  shows "the fields and the _id" ~expected:[ "_id"; "home"; "name" ] (Backend.query ~fields:names ());
  shows "the _id though it is not shown" ~expected:[ "_id"; "n" ] (Backend.query ~fields:(Bson.doc [ ("_id", Bson.int 0); ("n", Bson.int 1) ]) ());
  shows "what a window is sorted by" ~expected:[ "_id"; "at"; "home"; "name" ] (Backend.query ~fields:names ~sort:(Bson.doc [ ("at.hour", Bson.int (-1)) ]) ~limit:3 ());
  shows "for all but one field all of it" ~expected:[] (Backend.query ~fields:(Bson.doc [ ("name", Bson.int 0) ]) ());
  shows "for the element that was found all of it" ~expected:[] (Backend.query ~selector:(Bson.doc [ ("tags", Bson.int 3) ]) ~fields:(Bson.doc [ ("tags.$", Bson.int 1) ]) ())

let%fixture written_of_live ?before ?after at id place = Written (at, [ { id = Bson.int id; place; is_new = before = None; before; after } ])

let%test_unit "what is written while the first one reads is told once" =
  List.iter
    (fun limit ->
      let live = create () in
      let doc n = Bson.doc [ ("_id", Bson.int n) ] in
      let read _ () =
        Fanout.publish (fan live) (written_of_live 5 ~after:(doc 5) 5 5);
        Fanout.publish (fan live) (written_of_live 6 ~after:(doc 6) 6 6);
        (5, Seq.return (5, doc 5))
      in
      let told = ref [] in
      let stop = observe live ~read (Backend.query ~limit ()) (Observer.by_document ~added:(fun doc -> told := Diff.doc_id doc :: !told) ~changed:(fun _ _ -> ()) ~removed:ignore) in
      Hunt_unit.check_eq (Printf.sprintf "with the limit %d" limit) ~expected:[ "5"; "6" ] ~got:(List.rev !told);
      stop ())
    [ 0; 3 ]

let%test_unit "what goes while the first one reads it does not stay" =
  let live = create ~remember:true () in
  let read _ () = Fanout.publish (fan live) (written_of_live 5 1 0); (4, Seq.return (Observer.nowhere, Bson.doc [ ("_id", Bson.int 1); ("room", Bson.int 1) ])) in
  let shown = ref 0 in
  let stop = observe live ~read (Backend.query ~selector:(Bson.doc [ ("room", Bson.int 1) ]) ()) (Observer.by_document ~added:(fun _ -> incr shown) ~changed:(fun _ _ -> ()) ~removed:(fun _ -> decr shown)) in
  Hunt_unit.check_eq "gone" ~expected:0 ~got:!shown;
  stop ()

(* Another domain is telling of a change, and is held up by whom it tells: it is not over, and nothing comes after it. *)
let%test_unit "one who read before a change that is being told hears of it too" =
  let empty _ () = (0, Seq.empty) in
  let while_telling first second =
    let live = create ~remember:true () in
    let telling = Semaphore.Binary.make false and go_on = Semaphore.Binary.make false in
    let observe name tell = observe live ~read:empty (Backend.query ~fields:(Bson.doc [ (name, Bson.int 1) ]) ()) tell in
    let hold_up _ = Semaphore.Binary.release telling; Semaphore.Binary.acquire go_on in
    let stops = List.map (fun name -> observe name (if name = "slow" then hold_up else ignore)) [ first; second ] in
    let writer = Domain.spawn (fun () -> Fanout.publish (fan live) (written_of_live 1 ~after:(Bson.doc [ ("_id", Bson.int 1) ]) 1 1)) in
    Semaphore.Binary.acquire telling;
    let told = ref 0 in
    let stop = observe "quick" (fun _ -> incr told) in
    Semaphore.Binary.release go_on;
    Domain.join writer;
    Hunt_unit.check_eq "told once" ~expected:1 ~got:!told;
    List.iter (fun stop -> stop ()) (stop :: stops)
  in
  while_telling "quick" "slow";
  while_telling "slow" "quick"

let%test_unit "nothing is left of documents that have passed by" =
  let live = create ~remember:true () in
  let size () = Obj.reachable_words (Obj.repr live) in
  let doc n = Bson.doc [ ("_id", Bson.int n); ("n", Bson.int n) ] in
  let read found _ () = (0, List.to_seq found) in
  let stop = observe live ~read:(read []) (Backend.query ~sort:(Bson.doc [ ("n", Bson.int (-1)) ]) ~limit:10 ()) ignore in
  let pass n = Fanout.publish (fan live) (written_of_live n ~after:(doc n) n n) in
  List.iter pass (List.init 100 succ);
  let after_some = size () in
  List.iter pass (List.init 5000 (fun n -> n + 101));
  Hunt_unit.check "no more than after the first hundred" (size () < after_some + 1000);
  let all = List.init 5000 (fun n -> (Observer.nowhere, doc n)) in
  let stop_all = observe live ~read:(read all) (Backend.query ()) ignore in
  Hunt_unit.check "all of them" (size () > after_some + 50_000);
  stop_all ();
  Hunt_unit.check "nor when a query has gone that showed them all" (size () < after_some + 10_000);
  stop ()

let watch t ?(after = min_int) tell =
  let one w = tell (match w.after with Some doc when w.is_new -> Backend.Inserted doc | Some doc -> Updated doc | None -> Removed w.id) in
  let hear = function Written (at, writes) -> if at > after then List.iter one writes | Again at -> if at > after then tell Unknown in
  let sub = Fanout.subscribe t.fan hear in
  fun () -> Fanout.unsubscribe t.fan sub
