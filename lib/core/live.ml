type written = { at : int; id : Bson.t; place : int; is_new : bool; before : Bson.t option; after : Bson.t option }
type news = Written of written | Many of written Seq.t | Again of int

let written ?(place = Observer.nowhere) ?before ?after () =
  let id = match after with Some _ -> after | None -> before in
  { at = 0; id = Option.value ~default:Bson.Null (Option.bind id (fun doc -> Bson.get doc "_id")); place; is_new = before = None; before; after }

type found = int * (int * Bson.t) list

module Numbers = Map.Make (Int)

module Queries = Hashtbl.Make (struct
  type t = Backend.query

  let equal (a : t) (b : t) =
    a.skip = b.skip && a.limit = b.limit && Bson.same a.selector b.selector && Bson.same a.sort b.sort && Bson.same a.fields b.fields

  let hash (q : t) = Bson.hash (Array [ q.selector; q.sort; q.fields; Int q.skip; Int q.limit ])
end)

type told = { at : int; moves : Observer.move list }

(* What is not later than [seen] was in what he has read himself. *)
type listener = { count : int; mutable seen : int; mutable over : bool; hearer : told Hearer.t }

(* One query, and all that observe it. What it shows is changed by one fiber at a time: by the first one that reads it, for which
   the news wait, and from then on by the one that tells the news of the collection. *)
type group = {
  number : int;
  name : Backend.query;
  query : Observer.query;
  read : unit -> found;
  mutable shown : Observer.shown option; (* once it is read *)
  mutable at : int; (* as of when it was read *)
  mutable behind : bool; (* it has to be read, and that has not succeeded yet *)
  mutable members : int;
  mutable listeners : listener Numbers.t;
  mutable late : (listener * Observer.shown) list; (* see [line_up] *)
  mutable news : news Hearer.t;
  mutable route : group Routes.route option;
  mutable visited : int;
}

type t = {
  fan : news Fanout.t;
  remember : bool;
  each : (unit -> unit) list -> unit;
  failed : exn -> bool;
  lock : Mutex.t;
  groups : group Queries.t;
  routes : group Routes.t;
  holders : (string, group list) Hashtbl.t; (* for [remember]: nothing else leads from a document that is gone to who shows it *)
  mutable tardy : group Numbers.t; (* who hear of everything: those not read yet or [behind], and those with someone [late] *)
  mutable next : int;
  mutable visits : int;
  mutable heard : int; (* the latest that was told of *)
  mutable sub : news Fanout.sub option;
}

let create ?(remember = false) ?(each = List.iter (fun f -> f ())) ?(failed = fun _ -> false) () =
  { fan = Fanout.create (); remember; each; failed; lock = Mutex.create (); groups = Queries.create 16; routes = Routes.create (); holders = Hashtbl.create 16;
    tardy = Numbers.empty; next = 0; visits = 0; heard = min_int; sub = None }

let fan t = t.fan
let is_observed t = Fanout.count t.fan > 0
let locked t f = Mutex.protect t.lock f

(* ---- who shows a document ----------------------------------------------------------------------------- *)

let holders t id = Option.value ~default:[] (Hashtbl.find_opt t.holders id)
let hold t g id = if not (List.memq g (holders t id)) then Hashtbl.replace t.holders id (g :: holders t id)

let let_go t g id =
  match List.filter (( != ) g) (holders t id) with [] -> Hashtbl.remove t.holders id | others -> Hashtbl.replace t.holders id others

(* ---- the news ------------------------------------------------------------------------------------------- *)

(* with the lock held *)
let settle t g = if Option.is_some g.shown && List.is_empty g.late && not g.behind then t.tardy <- Numbers.remove g.number t.tardy

let tell listeners told = if not (List.is_empty told.moves) then Numbers.iter (fun _ l -> Hearer.tell l.hearer told) listeners

(* Whoever begins to observe finds what was shown and hears of the moves, or finds what is shown now. *)
let becomes t g shown change = tell (locked t (fun () -> change (); g.shown <- Some shown; g.listeners))

let rec read_again t g =
  locked t (fun () -> g.behind <- true; t.tardy <- Numbers.add g.number g t.tardy);
  match g.read () with
  | exception e when g.members > 0 && t.failed e -> read_again t g
  | at, found ->
    let was = Option.get g.shown and now = Observer.show g.query ~remember:t.remember (List.map (Observer.row g.query) found) in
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

(* One who had to read for himself may know more than the others, who hear of it later. The first change after his reading finds
   them as far as he is. From then on he hears what they do. *)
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

let evaluate t g news =
  if g.behind then read_again t g;
  match news with
  | Written { at; id; place; before; after; _ } ->
    line_up t g at;
    if at > g.at then begin
      match Observer.change g.query (Option.get g.shown) ~id ~place ~before ~after with
      | exception Observer.Read_again -> read_again t g
      | { shown; moves; let_go = gone } ->
        let change () =
          if t.remember then begin
            let id = Query.Diff.id_to_string id in
            if Observer.holds shown id then hold t g id;
            List.iter (let_go t g) gone
          end
        in
        becomes t g shown change { at; moves }
    end
  | Again at -> if at > g.at then read_again t g; line_up t g at
  | Many _ -> ()

let concerned t { at; id; before; after; _ } =
  t.heard <- max t.heard at;
  t.visits <- t.visits + 1;
  let found = ref [] in
  let visit g =
    if g.visited <> t.visits then begin
      g.visited <- t.visits;
      found := g :: !found
    end
  in
  Numbers.iter (fun _ g -> visit g) t.tardy;
  if t.remember then List.iter visit (holders t (Query.Diff.id_to_string id));
  Routes.find t.routes (Option.to_list before @ Option.to_list after) visit;
  !found

let everyone t at =
  t.heard <- max t.heard at;
  Queries.fold (fun _ g all -> g :: all) t.groups []

let rec hear t news =
  let tell g = Hearer.tell g.news news in
  match news with
  | Many all -> Seq.iter (fun written -> hear t (Written written)) all
  | Written _ | Again _ -> (
    match locked t (fun () -> match news with Written w -> concerned t w | Again at -> everyone t at | Many _ -> []) with
    | [] -> ()
    | [ g ] -> tell g
    | groups -> t.each (List.map (fun g () -> tell g) groups))

(* ---- observing -------------------------------------------------------------------------------------------- *)

(* With the lock held, down to [begin_with]. *)

let count t = t.next <- t.next + 1; t.next

let join t name ~read =
  match Queries.find_opt t.groups name with
  | Some g -> g.members <- g.members + 1; g
  | None ->
    let query = Observer.query name in
    let kept = t.remember || Observer.is_window query in
    let g =
      { number = count t; name; query; read = read (Observer.wide name); shown = (if kept then None else Some (Observer.show query ~remember:false []));
        at = min_int; behind = false; members = 1; listeners = Numbers.empty; late = []; news = Hearer.create ignore; route = None; visited = 0 }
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
        Hashtbl.reset t.holders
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

let find t g l ~known =
  let kept = t.remember || Observer.is_window g.query in
  let others_know =
    locked t (fun () ->
        match g.shown with
        | Some shown when (not kept) || known g.at -> g.listeners <- Numbers.add l.count l g.listeners; if kept then Some shown else None
        | _ -> None)
  in
  match others_know with
  | Some shown -> Observer.rows g.query shown
  | None ->
    let at, found = g.read () in
    let rows = List.map (Observer.row g.query) found in
    if not kept then begin
      l.seen <- at;
      rows
    end
    else begin
      let own = Observer.show g.query ~remember:t.remember rows in
      let shown, first = locked t (fun () -> begin_with t g l ~at ~known own) in
      if first then Hearer.ready g.news;
      Observer.rows g.query shown
    end

let observe t ?(known = fun _ -> Fanout.is_quiet t.fan) ~read name tell =
  let hear l (told : told) = if told.at > l.seen then List.iter (Hearer.contained tell) told.moves in
  let g, l =
    locked t (fun () ->
        let g = join t name ~read in
        let rec l = lazy { count = count t; seen = min_int; over = false; hearer = Hearer.create (fun told -> hear (Lazy.force l) told) } in
        (g, Lazy.force l))
  in
  let stop () = Hearer.leave l.hearer; locked t (fun () -> leave t g l) in
  match List.iter (fun r -> tell (Observer.added r)) (find t g l ~known) with
  | () -> Hearer.ready l.hearer; stop
  | exception e -> stop (); raise e

let watch t ?(after = min_int) tell =
  let one (w : written) =
    if w.at > after then tell (match w.after with Some doc when w.is_new -> Backend.Inserted doc | Some doc -> Updated doc | None -> Removed w.id)
  in
  let hear = function Written w -> one w | Many all -> Seq.iter one all | Again at -> if at > after then tell Unknown in
  let sub = Fanout.subscribe t.fan hear in
  fun () -> Fanout.unsubscribe t.fan sub
