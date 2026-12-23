type row = { doc : Bson.t; shown : Bson.t }

type listener = {
  added : row -> int -> before:row option -> unit;
  changed : row -> was:row -> int -> unit;
  moved : row -> int -> int -> before:row option -> unit;
  removed : row -> int -> unit;
  settled : unit -> unit;
}

(* A row with the place of its document in the collection, which decides between equal ones. *)
type placed = { place : int; row : row }

type list_ = {
  cursor : Minimongo.cursor;
  query : Observer.query;
  listener : listener;
  rows : Js.t; (* an array of [placed], in order *)
  since : int; (* what the collection had heard of when it was read *)
  mutable stale : bool;
  mutable told : bool;
  mutable over : bool;
}

type t = {
  data : Minimongo.t;
  mutable lists : list_ list;
  mutable watching : Minimongo.handle option;
  mutable heard : int; (* how many changes *)
  mutable waiting : (int * Minimongo.change) list; (* newest first *)
  mutable telling : bool;
  mutable transactions : int;
}

let create () = { data = Minimongo.create (); lists = []; watching = None; heard = 0; waiting = []; telling = false; transactions = 0 }
let data t = t.data

(* ---- one list ---------------------------------------------------------------------------- *)

let size l = Js.length l.rows
let at l i : placed = Js.(own (item l.rows i))
let put_in l i (r : placed) = ignore Js.(meth l.rows "splice" [| int i; int 0; any r |])
let take_out l i = ignore Js.(meth l.rows "splice" [| int i; int 1 |])
let row l doc = { doc; shown = Observer.project l.query doc }
let after l i = if i + 1 < size l then Some (at l (i + 1)).row else None

(* a listener that fails is not the fault of who writes *)
let tell l f = if not l.over then try f l.listener with e -> Error.throw_later e
let tell_change l f = l.told <- true; tell l f

let order l doc place (other : placed) =
  let c =
    match Query.Matcher.near l.query.selector with
    | Some near when Query.Sorter.fields l.query.order = [] -> let distance = Query.Matcher.distance near in Float.compare (distance doc) (distance other.row.doc)
    | _ -> Query.Sorter.compare l.query.order doc other.row.doc
  in
  if c <> 0 then c else if Query.Sorter.backwards l.query.order then Int.compare other.place place else Int.compare place other.place

(* where a document is, or would be *)
let find l doc place =
  let rec between low high =
    if low = high then low
    else
      let middle = (low + high) / 2 in
      if order l doc place (at l middle) > 0 then between (middle + 1) high else between low middle
  in
  between 0 (size l)

let add l place doc =
  let i = find l doc place and row = row l doc in
  put_in l i { place; row };
  tell_change l (fun to_ -> to_.added row i ~before:(after l i))

let remove l place doc =
  let i = find l doc place in
  let { row; _ } = at l i in
  take_out l i;
  tell_change l (fun to_ -> to_.removed row i)

let change l place ~was doc =
  let i = find l was place in
  let { row = was; _ } = at l i and now = row l doc in
  take_out l i;
  let j = find l doc place in
  put_in l j { place; row = now };
  if not (Bson.same was.shown now.shown) then tell_change l (fun to_ -> to_.changed now ~was i);
  if i <> j then tell_change l (fun to_ -> to_.moved now i j ~before:(after l j))

let by_place rows =
  let table = Table.create () in
  List.iter (fun (place, doc) -> Table.replace table place doc) rows;
  table

let refresh l =
  l.stale <- false;
  let was = List.map (fun (r : placed) -> (r.place, r.row.doc)) (Js.to_list l.rows) and now = Minimongo.rows l.cursor in
  let known = by_place was and wanted = by_place now in
  List.iter (fun (place, doc) -> if not (Table.mem wanted place) then remove l place doc) was;
  List.iter
    (fun (place, doc) ->
      match Table.find_opt known place with
      | None -> add l place doc
      | Some was -> if was != doc then change l place ~was doc)
    now

(* Whether a document in the selector can have to do with the window: it cannot if it comes after the last row of a full one. *)
let in_reach l place doc =
  let n = size l in
  l.query.limit = 0 || n < l.query.limit || order l doc place (at l (n - 1)) <= 0

let hear l (c : Minimongo.change) =
  let selected = function Some d when Query.Matcher.matches l.query.selector d -> Some d | _ -> None in
  match (selected c.old_doc, selected c.new_doc) with
  | None, None -> ()
  | was, now when l.query.skip > 0 || l.query.limit > 0 ->
    if List.exists (in_reach l c.place) (Option.to_list was @ Option.to_list now) then l.stale <- true
  | None, Some doc -> add l c.place doc
  | Some doc, None -> remove l c.place doc
  | Some was, Some doc -> change l c.place ~was doc

(* ---- telling them --------------------------------------------------------------------------- *)

let stop t l =
  l.over <- true;
  t.lists <- List.filter (fun other -> other != l) t.lists;
  if t.lists = [] then begin
    Option.iter (fun (h : Minimongo.handle) -> h.stop ()) t.watching;
    t.watching <- None;
    t.waiting <- []
  end

(* a query that MongoDB refuses for one of the documents has no more to say *)
let each t f = List.iter (fun l -> if not l.over then try f l with e -> stop t l; Error.throw_later e) t.lists

(* A listener may write, so there can always be more. *)
let rec tell_all t =
  match t.waiting with
  | [] ->
    let stale = List.exists (fun l -> l.stale) t.lists in
    each t (fun l -> if l.stale then refresh l);
    if not stale then each t (fun l -> if l.told then begin l.told <- false; tell l (fun to_ -> to_.settled ()) end);
    if stale || t.waiting <> [] then tell_all t
  | waiting ->
    t.waiting <- [];
    List.iter (fun (number, c) -> each t (fun l -> if number > l.since then hear l c)) (List.rev waiting);
    tell_all t

let let_know t =
  if t.lists <> [] && t.transactions = 0 && not t.telling then begin
    t.telling <- true;
    tell_all t;
    t.telling <- false
  end

let write t f =
  match f t.data with
  | result -> let_know t; result
  | exception e -> let_know t; raise e

let follow t cursor listener =
  if t.watching = None then
    t.watching <- Some (Minimongo.watch t.data (fun c -> t.heard <- t.heard + 1; t.waiting <- (t.heard, c) :: t.waiting));
  let query = Minimongo.query cursor in
  let l = { cursor; query; listener; rows = Js.array [||]; since = t.heard; stale = false; told = false; over = false } in
  let rows = List.map (fun (place, doc) -> { place; row = row l doc }) (Minimongo.rows cursor) in
  List.iter (fun r -> Js.push l.rows (Js.any r)) rows;
  t.lists <- t.lists @ [ l ];
  (* what it writes itself, it hears of after that *)
  let telling = t.telling in
  t.telling <- true;
  let failed =
    match List.iteri (fun i r -> listener.added r.row i ~before:None) rows; listener.settled () with
    | () -> None
    | exception e -> stop t l; Some e
  in
  t.telling <- telling;
  let_know t;
  Option.iter raise failed;
  l

(* ---- transactions ----------------------------------------------------------------------------- *)

type transaction = { before : Minimongo.snapshot; told_later : (int * Minimongo.change) list; known : list_ list }

let start t =
  t.transactions <- t.transactions + 1;
  { before = Minimongo.tx_snapshot t.data; told_later = t.waiting; known = t.lists }

let commit t _ =
  t.transactions <- t.transactions - 1;
  let_know t

let roll_back t transaction =
  Minimongo.tx_restore t.data transaction.before;
  t.waiting <- transaction.told_later;
  (* one that began meanwhile has seen what never was *)
  List.iter (fun l -> if not (List.memq l transaction.known) then l.stale <- true) t.lists;
  commit t transaction
