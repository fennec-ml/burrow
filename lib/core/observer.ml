open Query

type query = { selector : Matcher.t; order : Sorter.t; skip : int; limit : int; projection : Projection.t }

(* MongoDB looks at the projection before the sort, which shows in what it refuses *)
let query ?vars (q : Backend.query) =
  let selector = Matcher.compile ?vars q.selector in
  let projection = Projection.compile ?vars q.fields in
  { selector; projection; order = Sorter.of_find q.sort; skip = Int.max 0 q.skip; limit = abs q.limit }

let wanted q = if q.limit = 0 || q.limit > max_int - q.skip then max_int else q.skip + q.limit

let project q doc =
  if Projection.positional q.projection then Projection.apply ?position:(Matcher.position q.selector doc) q.projection doc
  else Projection.apply q.projection doc

type t = {
  query : query;
  window : unit -> Bson.t list;
  added : string -> Bson.t -> unit;
  changed : string -> Bson.t -> string list -> unit;
  removed : string -> unit;
  shown : (string, Bson.t) Hashtbl.t; (* what the observer has been told, where that is needed to know what is new *)
  mutable last : Bson.t option;
}

let create query ~window ~added ~changed ~removed = { query; window; added; changed; removed; shown = Hashtbl.create 16; last = None }
let bounded t = t.query.skip > 0 || t.query.limit > 0
let fields t doc = Diff.fields_without_id (project t.query doc)

let tell_change t id ~was ~now =
  match Diff.diff_fields ~old_doc:was ~new_doc:now with [], [] -> () | set, cleared -> t.changed id (Bson.Document set) cleared

(* The last document of a full window is remembered: what sorts behind it cannot come in, and that is most of what is
   written. *)
let show t docs =
  let { skip; limit; _ } = t.query in
  t.last <- (if skip = 0 && limit > 0 && List.compare_length_with docs limit = 0 then List.nth_opt docs (limit - 1) else None);
  let docs = List.map (fun d -> (Diff.doc_id d, fields t d)) docs in
  let now = Hashtbl.create 64 in
  List.iter (fun (id, _) -> Hashtbl.replace now id ()) docs;
  let gone = Hashtbl.fold (fun id _ gone -> if Hashtbl.mem now id then gone else id :: gone) t.shown [] in
  List.iter (fun id -> Hashtbl.remove t.shown id; t.removed id) gone;
  List.iter
    (fun (id, now) ->
      let was = Hashtbl.find_opt t.shown id in
      Hashtbl.replace t.shown id now;
      match was with None -> t.added id now | Some was -> tell_change t id ~was ~now)
    docs

let start t docs = if bounded t then show t docs else List.iter (fun d -> t.added (Diff.doc_id d) (fields t d)) docs

let matching t = function Some d when Matcher.matches t.query.selector d -> Some d | _ -> None
let enters t now = match (t.last, now) with Some last, Some d -> Sorter.compare t.query.order d last <= 0 | _, now -> now <> None

let change t ~before ~after =
  match (matching t before, matching t after) with
  | None, None -> ()
  | was, now when bounded t ->
    let inside = function Some d -> t.query.skip > 0 || Hashtbl.mem t.shown (Diff.doc_id d) | None -> false in
    if inside was || inside now || enters t now then show t (t.window ())
  | None, Some d -> t.added (Diff.doc_id d) (fields t d)
  | Some d, None -> t.removed (Diff.doc_id d)
  | Some a, Some b -> tell_change t (Diff.doc_id b) ~was:(fields t a) ~now:(fields t b)

let follow t id after =
  let now = matching t after in
  if bounded t then t.query.skip > 0 || Hashtbl.mem t.shown id || enters t now
  else begin
    (match (Hashtbl.find_opt t.shown id, Option.map (fields t) now) with
     | None, None -> ()
     | was, Some now ->
       Hashtbl.replace t.shown id now;
       (match was with None -> t.added id now | Some was -> tell_change t id ~was ~now)
     | Some _, None -> Hashtbl.remove t.shown id; t.removed id);
    false
  end
