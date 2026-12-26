open Query

type doc = Bson.t
type change_op = Insert | Update | Remove
type change = { op : change_op; id : string; place : int; new_doc : doc option; old_doc : doc option }

(* Everything a collection holds, as one value that never changes: a reader takes it and needs no lock, and a transaction
   keeps the old one. *)
type snapshot = {
  collation : Collation.t option;
  docs : Docs.t;
  ids : Entries.t;
  version : int;
  indexes : Indexes.t option;
  validator : (Bson.t * Matcher.t) option;
}

type t = { number : int; writing : Mutex.t; state : snapshot Atomic.t; live : Live.t; gen_id : unit -> string }

let empty = { collation = None; docs = Docs.empty; ids = Entries.empty; version = 0; indexes = None; validator = None }
let made = Atomic.make 0
let holding state gen_id = { number = Atomic.fetch_and_add made 1; writing = Mutex.create (); state = Atomic.make state; live = Live.create (); gen_id }
let plain ?(gen_id = fun () -> Id.random_id ()) () = holding empty gen_id
let create ?gen_id () = Modifier.whole (); plain ?gen_id ()

(* What is written goes into the queue together with the new state, and out to the observers after the lock. *)
let become t state writes =
  let version = state.version + 1 in
  Atomic.set t.state { state with version };
  if writes <> [] && Live.is_observed t.live then Fanout.enqueue (Live.fan t.live) (Written (version, writes))

let commit t f =
  let result =
    Mutex.protect t.writing (fun () ->
        let state, writes, result = f (Atomic.get t.state) in
        become t state writes;
        result)
  in
  Fanout.pump (Live.fan t.live);
  result

let changing t f = commit t (fun s -> (f s, [], ()))

type handle = { stop : unit -> unit }

let listen t f =
  let fan = Live.fan t.live in
  let sub = Fanout.subscribe fan (function Live.Written (_, writes) -> List.iter f writes | Again _ -> ()) in
  { stop = (fun () -> Fanout.unsubscribe fan sub) }

(* ---- indexes ------------------------------------------------------------------ *)

let specs s = Option.fold ~none:[] ~some:Indexes.specs s.indexes

let ensure_index ?partial ?expire_after ?options ?collation ?name ?(unique = false) ?(sparse = false) t ~keys =
  let name = match name with Some name -> name | None -> Key.usual_name keys in
  let said = Vars.collated collation Vars.none in
  changing t (fun s ->
      let { Vars.collation; _ } = Vars.within s.collation said in
      let spec = Key.spec ~name ~unique ~sparse ?partial ?expire_after ?options ?collation keys in
      if Key.known spec (specs s) then s
      else begin
        Key.check_build spec;
        Key.check_number ~of_:"a collection in memory" ~before:(1 + List.length (specs s)) [ spec ];
        { s with indexes = Some (Indexes.add s.indexes spec (Docs.to_seq (Fun.const true) s.docs)) }
      end)

let%fixture one () = Bson.int 1
let%fixture refused what code f = Hunt_unit.check_raises what (function Refused.Refused (c, _) -> c = code | _ -> false) f

(* what takes so many of something, and what it says to one more *)
let%fixture up_to most code what f =
  ignore (f most);
  refused (Printf.sprintf "%s: %d" what (most + 1)) code (fun () -> f (most + 1))

let%test_unit "the indexes of a collection" =
  let with_indexes n =
    let c = create () in
    for k = 1 to n do ensure_index c ~name:(string_of_int k) ~keys:(Bson.doc [ (Printf.sprintf "f%d" k, one ()) ]) ~unique:false ~sparse:false done
  in
  up_to 63 67 "indexes beside that of the _id" with_indexes

let drop_index t ~name = changing t (fun s -> { s with indexes = Option.bind s.indexes (fun i -> Indexes.drop i name) })
let indexes t = specs (Atomic.get t.state)
let index_names t = List.map (fun (i : Key.spec) -> i.name) (indexes t)

(* ---- reading --------------------------------------------------------------------- *)

let key_of s id = Key_codec.encode (Collation.entry s.collation id)
let place_of s id = Entries.find (key_of s id) s.ids

(* where the documents of these ids are, if a selector says so *)
let rec by_id s (node : Selector.node) =
  let place id = Entries.find (Key_codec.encode id) s.ids in
  match node with
  | Field ("_id", c) -> (
    match Selector.values ?collation:s.collation c with
    | Some [ id ] -> Some (Option.to_list (place id))
    | ids -> Option.map (fun ids -> List.sort_uniq Int.compare (List.filter_map place ids)) ids)
  | And l -> List.find_map (by_id s) l
  | Doc { known = Some node; _ } -> by_id s node
  | _ -> None

let look ?(reading = true) ?scored s selector order ~wanted : Indexes.found =
  let backwards = Sorter.backwards order and node = Matcher.node selector in
  let of_places places : Indexes.found =
    { docs = List.to_seq (List.map (fun at -> (at, Docs.find s.docs at)) places);
      sorted = false;
      exact = (match node with Field _ -> true | _ -> false);
      count = (fun () -> List.length places);
      stages = (fun () -> Bson.doc [ ("stage", Bson.str "IDHACK") ]) }
  in
  let of_index () =
    Option.bind s.indexes (fun (i : Indexes.t) -> i.find ~collation:s.collation ~ids:s.ids ~docs:s.docs ?scored selector order ~reading ~wanted)
  in
  let is_text = Matcher.has_text selector in
  if is_text && s.indexes = None then Refused.refuse 27 "text index required for $text query";
  match if backwards then None else match if is_text then None else by_id s node with Some places -> Some (of_places places) | None -> of_index () with
  | Some found -> found
  | None ->
    let docs = Docs.to_seq ~backwards (Matcher.matches selector) s.docs in
    let direction = if backwards then "backward" else "forward" in
    { docs;
      sorted = false;
      exact = true;
      count = (fun () -> if Matcher.is_all selector then Entries.size s.ids else Seq.length docs);
      stages = (fun () -> Bson.doc [ ("stage", Bson.str "COLLSCAN"); ("direction", Bson.str direction) ]) }

(* those that match, after the first [skip] of them and no more than [limit] *)
let rec part keep ~skip ~limit docs () =
  if limit = 0 then Seq.Nil
  else
    match docs () with
    | Seq.Nil -> Seq.Nil
    | Cons ((_, doc), rest) when not (keep doc) -> part keep ~skip ~limit rest ()
    | Cons (_, rest) when skip > 0 -> part keep ~skip:(skip - 1) ~limit rest ()
    | Cons (found, rest) -> Seq.Cons (found, part keep ~skip ~limit:(limit - 1) rest)

let matching selector (found : Indexes.found) ~skip ~limit =
  if found.exact && skip = 0 && limit = max_int then found.docs
  else part (if found.exact then Fun.const true else Matcher.matches selector) found.docs ~skip ~limit

type cursor = { coll : t; asked : Backend.query; query : Observer.query }

let prepared s asked = Observer.plain ?collation:s.collation asked
let of_query coll asked = { coll; asked; query = prepared (Atomic.get coll.state) asked }
let find t ?selector ?sort ?skip ?limit ?fields ?collation () = of_query t (Backend.query ?selector ?sort ?skip ?limit ?fields ?collation ())

let from_near_to_far s ~limit (near : Matcher.near) =
  let nearest = Best.make limit (fun (a, _) (b, _) -> Float.compare a b) and distance = Matcher.distance near in
  let add ((_, doc) as placed) = let d = distance doc in if Geo.is_in_range near.centre d then Best.add nearest (d, placed) in
  Seq.iter add (matching near.others (look s near.others Sorter.none ~wanted:max_int) ~skip:0 ~limit:max_int);
  List.map snd (Best.list nearest)

(* what a query finds, each document with its place *)
let placed s (q : Observer.query) =
  let wanted = Observer.wanted q in
  let part_of docs = part (Fun.const true) ~skip:q.skip ~limit:(wanted - q.skip) (List.to_seq docs) in
  let told docs = Scored.all_told q.tell docs in
  match Matcher.near q.selector with
  | Some near when Sorter.fields q.order = [] -> told (part_of (from_near_to_far s near ~limit:wanted))
  | _ ->
    let found = look s ~scored:q.scored q.selector q.order ~wanted in
    if found.sorted || Sorter.fields q.order = [] then told (matching q.selector found ~skip:q.skip ~limit:(wanted - q.skip))
    else part_of (Sorter.sort_by ~limit:wanted q.order snd (told (matching q.selector found ~skip:0 ~limit:max_int)))

let window s cur = Seq.map snd (placed s cur.query)
let listed s cur = List.map snd (List.of_seq (placed s cur.query))
let query cur = cur.query
let project cur doc = Observer.project cur.query doc
let state cur = Atomic.get cur.coll.state
let rows cur = List.of_seq (placed (state cur) { cur.query with scored = false })
let fetch cur = List.map (project cur) (listed (state cur) cur)

(* all that match the selector, whatever the rest of the query says *)
let selected cur = placed (state cur) { cur.query with order = Sorter.none; skip = 0; limit = 0 }

let counted s selector =
  let found = look s selector Sorter.none ~reading:false ~wanted:max_int in
  if found.exact then found.count () else Seq.length (matching selector found ~skip:0 ~limit:max_int)

let count cur = counted (state cur) cur.query.selector

let is_empty cur = Seq.is_empty (placed (state cur) { cur.query with order = Sorter.none; skip = 0; limit = 1 })
let for_each cur f = List.iter f (fetch cur)
let map cur f = List.map f (fetch cur)
let explain cur = (look (state cur) cur.query.selector cur.query.order ~wanted:(Observer.wanted cur.query)).stages ()
let first cur = Option.map (fun (d, _) -> project cur d) (Seq.uncons (window (state cur) { cur with query = { cur.query with limit = 1 } }))
let find_one t ?selector ?sort ?skip ?fields ?collation () = first (find t ?selector ?sort ?skip ?fields ?collation ())

let distinct t ~key ?selector ?collation () =
  let cur = find t ?selector ?collation () in
  Distinct.values ?collation:cur.query.collation (Distinct.path key) (Seq.map snd (selected cur))

(* ---- writing ------------------------------------------------------------------------ *)

let ensure_collation t spec =
  let collation = Collation.of_collection spec in
  let is_new s = s.version = 0 in
  changing t (fun s ->
      if is_new s || Collation.same s.collation collation then { s with collation }
      else Refused.refuse 48 "the collection is there already, but with another collation than %s" (Bson.to_string spec))

let set_validator t v =
  changing t (fun s -> { s with validator = Option.map (fun v -> (v, Matcher.compile ~vars:{ Vars.none with collation = s.collation } v)) v })

let valid s doc = match s.validator with None -> true | Some (_, m) -> Matcher.matches m doc
let validate s doc = match s.validator with Some (rule, _) when not (valid s doc) -> Invalid.refuse ?collation:s.collation ~rule doc | _ -> ()

let id_of doc = Option.value ~default:Bson.Null (Bson.get doc "_id")

let inserted place doc = Live.written ~place ~after:doc ()
let updated place old doc = Live.written ~place ~before:old ~after:doc ()
let removed place old = Live.written ~place ~before:old ()

let with_id t doc =
  let id, doc = Id.given doc ~make:(fun () -> Bson.String (t.gen_id ())) in
  Id.check id;
  doc

let move s at ?before ?after () = Option.map (fun (i : Indexes.t) -> i.move ~at ~before ~after) s.indexes
let replacing s at before after = { s with docs = Docs.replace at after s.docs; indexes = move s at ~before ~after () }

let placing s doc =
  let id = id_of doc and at = Docs.next s.docs in
  match Entries.add ~alone:true (key_of s id) at s.ids with
  | ids -> { s with docs = Docs.add doc s.docs; ids; indexes = move s at ~after:doc () }
  | exception Entries.Taken -> Key.duplicate Key.id [ id ]

let adding way s doc =
  Limits.check way doc;
  validate s doc;
  placing s doc

let insert t doc =
  commit t (fun s ->
      let doc = Calendar.stamp (with_id t doc) in
      (adding Insert s doc, [ inserted (Docs.next s.docs) doc ], Diff.id_to_string (id_of doc)))

let%fixture up () = Bson.int 1
let%fixture down () = Bson.int (-1)

(* ---- at random ----------------------------------------------------------------------------------- *)
let%fixture pick l = List.nth l (Random.int (List.length l))

let%fixture some most f = List.init (Random.int (most + 1)) (fun _ -> f ())
let%fixture fields_of f l = Bson.doc (List.sort_uniq (fun (a, _) (b, _) -> compare a b) (List.map (fun n -> (n, f ())) l))

let%fixture scalar () : Bson.t =
  match Random.int 12 with
  | 0 -> Null
  | 1 -> pick [ Bson.Float 2.5; Float nan; Float 3.; Decimal128 "2"; Int64 4L; Float (-0.) ]
  | 2 | 3 -> Bson.str (pick [ ""; "x"; "xy"; "y" ])
  | 4 -> pick [ Bson.Bool true; Date 0L; Regex { pattern = "x"; options = "" } ]
  | _ -> Bson.int (Random.int 4)

let%fixture rec value depth : Bson.t =
  match if depth = 0 then 9 else Random.int 9 with
  | 0 | 1 -> Bson.array (some 3 (fun () -> value (depth - 1)))
  | 2 | 3 -> fields_of (fun () -> value (depth - 1)) (some 2 (fun () -> pick [ "k"; "m"; "0"; "k.m" ]))
  | _ -> scalar ()

let%fixture paths = [ "a"; "b"; "c"; "a.k"; "a.m"; "b.k"; "a.0"; "a.0.k"; "b.k.m"; "n"; "_id" ]

let%fixture rec condition () : Bson.t =
  match Random.int 15 with
  | 14 ->
    pick
      [ Bson.doc []; Bson.array []; Bson.doc [ ("$exists", Bool true); ("$ne", scalar ()) ]; Bson.doc [ ("$ne", Null) ]; Bson.doc [ ("$type", Bson.array [ Bson.str "object"; Bson.int 16 ]) ]; Bson.doc [ ("$gt", Min_key) ] ]
  | 0 -> Bson.doc [ (pick [ "$gt"; "$gte"; "$lt"; "$lte"; "$ne" ], scalar ()) ]
  | 1 -> Bson.doc [ ("$gte", scalar ()); ("$lt", scalar ()) ]
  | 2 | 3 | 4 -> Bson.doc [ (pick [ "$in"; "$in"; "$nin" ], Bson.array (some 4 (fun () -> value 1))) ]
  | 5 -> Bson.doc [ ("$exists", Bool (Random.bool ())) ]
  | 6 ->
    let of_element = [ Bson.doc [ ("$gte", scalar ()) ]; fields_of condition [ pick [ "k"; "m" ] ]; Bson.doc [ ("$elemMatch", Bson.doc [ ("$gte", scalar ()) ]) ] ] in
    Bson.doc [ ("$elemMatch", pick of_element) ]
  | 7 -> Bson.doc [ ("$type", pick [ Bson.str "number"; Bson.str "array"; Bson.int 10 ]) ]
  | 8 -> Bson.doc [ ("$regex", Bson.str (pick [ "^x"; "y" ])) ]
  | _ -> scalar ()

let%fixture rec selector depth =
  match if depth = 0 then 0 else Random.int 8 with
  | 6 -> Bson.doc [ ("$or", Bson.array (List.init (1 + Random.int 3) (fun _ -> selector (depth - 1)))) ]
  (* through one index *)
  | 5 -> let field = pick paths in Bson.doc [ ("$or", Bson.array (List.init (2 + Random.int 2) (fun _ -> fields_of condition (field :: some 1 (fun () -> pick paths))))) ]
  | 7 -> Bson.doc [ ("$and", Bson.array [ selector (depth - 1); selector (depth - 1) ]) ]
  | _ -> fields_of condition (List.init (1 + Random.int 2) (fun _ -> pick paths))

let%fixture index ?(unique = false) ?(sparse = false) ?partial ?options keys c =
  ensure_index c ~name:(Bson.to_string (Bson.doc keys)) ~keys:(Bson.doc keys) ~unique ~sparse ?partial ?options

let%fixture attempt f = match f () with x -> Ok x | exception Refused.Refused _ -> Error ()
let%fixture answer c q = attempt (fun () -> let found = of_query c q in (fetch found, count found, is_empty found, first found))

(* asks both *)
let%fixture same_answer indexed bare q =
  let got = answer indexed q and expected = answer bare q in
  if compare got expected <> 0 then
    let show = function Ok (docs, n, _, _) -> Printf.sprintf "%d: %s" n (Bson.to_string (Bson.array docs)) | Error () -> "refused" in
    Hunt_unit.fail
      (Printf.sprintf "%s, sort %s, skip %d, limit %d, by %s\n%s\nbut without an index\n%s" (Bson.to_string q.Backend.selector) (Bson.to_string q.sort) q.skip q.limit
         (Bson.to_string (explain (of_query indexed q))) (show got) (show expected))

let%fixture filled docs = let c = create () in List.iter (fun x -> ignore (insert c x)) docs; c

let%test_unit "and where random questions seldom get to" =
  let ask docs index ?(sort = []) selector =
    let docs = List.mapi (fun n fields -> Bson.doc (("_id", Bson.int n) :: fields)) docs in
    let indexed = filled docs in
    index indexed;
    same_answer indexed (filled docs) (Backend.query ~selector:(Bson.doc selector) ~sort:(Bson.doc sort) ())
  in
  let at_least n = Bson.doc [ ("$gte", Bson.int n) ] in
  (* those that sort alike are not next to each other in the index, for others are among them *)
  ask [ [ ("a", Bson.int 5); ("b", Bson.int 2) ]; [ ("a", Bson.int 3); ("b", Bson.int 1) ]; [ ("a", Bson.int 1); ("b", Bson.int 2) ] ] (index [ ("a", up ()); ("b", up ()) ]) [ ("a", at_least 0); ("b", Bson.int 2) ] ~sort:[ ("b", up ()) ];
  (* a document is there with other values than the one that is asked for *)
  ask [ [ ("a", Bson.int 1); ("b", Bson.int 2) ]; [ ("a", Bson.int 1); ("b", Bson.array [ Bson.int 1; Bson.int 2 ]) ] ] (index [ ("a", up ()); ("b", up ()) ]) [ ("a", at_least 0); ("b", Bson.int 2) ] ~sort:[ ("a", up ()) ];
  (* a sparse index does not know that an element has no such field, and a sort goes by that *)
  ask [ [ ("a", Bson.array [ Bson.doc [ ("k", Bson.int 0) ] ]) ]; [ ("a", Bson.array [ Bson.doc [ ("k", Bson.int 1) ]; Bson.doc [] ]) ] ] (index ~sparse:true [ ("a.k", up ()) ]) [ ("a.k", at_least 0) ] ~sort:[ ("a.k", up ()) ];
  (* of an array in the array the index has the whole *)
  ask [ [ ("a", Bson.array [ Bson.array [ Bson.int 1; Bson.int 2 ] ]) ]; [ ("a", Bson.array [ Bson.int 1 ]) ] ] (index [ ("a", up ()) ]) [ ("a", Bson.doc [ ("$elemMatch", Bson.doc [ ("$elemMatch", Bson.doc [ ("$gte", Bson.int 1) ]) ]) ]) ];
  (* 1 is no int alone *)
  ask [ [ ("a", Bson.int 1) ]; [ ("a", Float 1.) ] ] (index ~partial:(Bson.doc [ ("a", Bson.doc [ ("$type", Bson.str "int") ]) ]) [ ("b", up ()) ]) [ ("a", Bson.int 1) ]

(* ---- which one is used ----------------------------------------------------------------------------- *)
let%fixture posts () =
  let c = create () in
  index [ ("status", up ()); ("created", down ()) ] c;
  index [ ("tags", up ()) ] c;
  index ~sparse:true [ ("pinned", up ()) ] c;
  for n = 0 to 1999 do
    let pinned = if n mod 100 = 0 then [ ("pinned", Bson.int n) ] else [] in
    ignore (insert c (Bson.doc ([ ("_id", Bson.int n); ("status", Bson.int (n mod 4)); ("created", Bson.int (n * 7 mod 2000)); ("tags", Bson.array [ Bson.int (n mod 50); Bson.int (n mod 7) ]) ] @ pinned)))
  done;
  c

let%test_unit "an index is used where it helps [budget 250ms: a collection large enough that it does]" =
  let rec shown e = match Bson.(get_string e "indexName", get_string e "stage", get_list e "inputStages") with
    | _, Some stage, Some inputs -> stage ^ " of " ^ String.concat ", " (List.sort_uniq compare (List.map shown inputs))
    | Some name, _, _ -> name ^ (if Bson.get_string e "direction" = Some "backward" then " backward" else "")
    | None, stage, _ -> Option.get stage
  in
  let by ?(sort = []) ?(limit = 0) selector expected =
    let c = find (posts ()) ~selector:(Bson.doc selector) ~sort:(Bson.doc sort) ~limit () in
    Hunt_unit.check_eq (Bson.to_string (Bson.doc selector)) ~show:Fun.id ~expected ~got:(shown (explain c))
  in
  let feed = "{status: 1, created: -1}" in
  by [ ("status", Bson.int 1) ] feed;
  by [ ("status", Bson.int 1) ] ~sort:[ ("created", down ()) ] ~limit:20 feed;
  by [ ("status", Bson.int 1) ] ~sort:[ ("created", up ()) ] ~limit:20 (feed ^ " backward");
  by [ ("status", Bson.doc [ ("$in", Bson.array [ Bson.int 1; Bson.int 2 ]) ]) ] ~sort:[ ("created", down ()) ] ~limit:20 feed;
  by [ ("status", Bson.int 1); ("created", Bson.doc [ ("$lt", Bson.int 100) ]) ] feed;
  by [ ("status", Bson.doc [ ("$gt", Bson.int 9) ]) ] feed;
  by [ ("tags", Bson.int 30) ] "{tags: 1}";
  by [ ("$or", Bson.array [ Bson.doc [ ("tags", Bson.int 30) ]; Bson.doc [ ("status", Bson.int 3); ("created", Bson.int 5) ] ]) ] ("OR of {status: 1, created: -1}, {tags: 1}");
  by [ ("$or", Bson.array [ Bson.doc [ ("status", Bson.int 1) ]; Bson.doc [ ("status", Bson.int 3); ("created", Bson.int 5) ] ]) ] feed;
  by
    [ ("$or", Bson.array [ Bson.doc [ ("created", Bson.doc [ ("$lt", Bson.int 5) ]) ]; Bson.doc [ ("created", Bson.int 5); ("_id", Bson.doc [ ("$lt", Bson.int 5) ]) ] ]); ("status", Bson.int 1) ]
    ~sort:[ ("created", down ()) ] ~limit:20 feed;
  by [ ("pinned", Bson.doc [ ("$gt", Bson.int 5) ]) ] "{pinned: 1}";
  by [ ("_id", Bson.int 5); ("status", Bson.int 1) ] "IDHACK";
  (* not everything is in it *)
  by [] ~sort:[ ("pinned", up ()) ] "COLLSCAN";
  by [ ("pinned", Null) ] "COLLSCAN";
  (* the second field of an index says nothing without the first *)
  by [ ("created", Bson.int 5) ] "COLLSCAN";
  by [ ("status", Bson.doc [ ("$gte", Bson.int 0) ]) ] "COLLSCAN"

let%fixture sorted doc = Bson.to_string (Document (List.sort compare (List.remove_assoc "_id" (Bson.fields doc))))
let%fixture found c query = List.sort compare (List.map (fun doc -> (Diff.doc_id doc, sorted doc)) (fetch (of_query c query)))

let%fixture counting c query =
  let reads = ref 0 in
  let live = Live.create () in
  let read q () = incr reads; (0, Seq.mapi (fun at doc -> (at, doc)) (List.to_seq (fetch (of_query c q)))) in
  (live, reads, fun tell -> Live.observe live ~read query tell)

let%fixture written ?before ?after at id place = Live.Written (at, [ { id = Bson.int id; place; is_new = before = None; before; after } ])

let%test_unit "the same query is one, however many observe it" =
  let c = create () in
  List.iter (fun n -> ignore (insert c (Bson.doc [ ("_id", Bson.int n); ("n", Bson.int n) ]))) (List.init 30 Fun.id);
  let live, reads, observe = counting c (Backend.query ~sort:(Bson.doc [ ("n", Bson.int 1) ]) ~limit:5 ()) in
  let told = Array.make 100 0 in
  let stops = List.init 100 (fun who -> observe (fun _ -> told.(who) <- told.(who) + 1)) in
  Hunt_unit.check_eq "read once" ~expected:1 ~got:!reads;
  Hunt_unit.check_eq "each has all" ~expected:500 ~got:(Array.fold_left ( + ) 0 told);
  Fanout.publish (Live.fan live) (written 1 ~after:(Bson.doc [ ("_id", Bson.int 77); ("n", Bson.int (-1)) ]) 77 77);
  Hunt_unit.check_eq "one out, one in, for each" ~expected:700 ~got:(Array.fold_left ( + ) 0 told);
  Hunt_unit.check_eq "nothing is read for that" ~expected:1 ~got:!reads;
  List.iter (fun stop -> stop (); stop ()) stops;
  Hunt_unit.check_eq "nobody listens any more" ~expected:0 ~got:(Fanout.count (Live.fan live))

(* As from a server, which does not say how a document was, and tells of a change some time after it can be read: with the
   document as it was then or, if it is [looked_up], as it is when the news is sent. *)
let%fixture behind ~looked_up =
  let random = Random.State.make [| 3 |] in
  let any n = Random.State.int random n in
  let live = Live.create ~remember:true () in
  let docs = Hashtbl.create 16 and time = ref 0 and on_their_way = Queue.create () in
  let query = Backend.query ~selector:(Bson.doc [ ("room", Bson.int 1) ]) () in
  let limited = Backend.query ~selector:(Bson.doc [ ("room", Bson.int 1) ]) ~sort:(Bson.doc [ ("n", Bson.int 1); ("_id", Bson.int 1) ]) ~limit:3 () in
  let all () = List.map snd (List.sort compare (Hashtbl.fold (fun id doc all -> (id, doc) :: all) docs [])) in
  let find (q : Backend.query) =
    let c = create () in
    List.iter (fun doc -> ignore (insert c doc)) (all ());
    fetch (of_query c q)
  in
  let write () =
    let id = any 12 in
    incr time;
    if any 4 = 0 then Hashtbl.remove docs id else Hashtbl.replace docs id (Bson.doc [ ("_id", Bson.int id); ("room", Bson.int (any 2)); ("n", Bson.int (any 6)); ("at", Bson.int !time) ]);
    Queue.add (!time, id, Hashtbl.find_opt docs id) on_their_way
  in
  let hear () =
    match Queue.take_opt on_their_way with
    | None -> ()
    | Some (at, id, doc) ->
      let after = if looked_up then Hashtbl.find_opt docs id else doc in
      Fanout.publish (Live.fan live) (written ?after at id Observer.nowhere)
  in
  (* and much can happen until the answer is there *)
  let read q () =
    let found = (!time, Seq.map (fun doc -> (Observer.nowhere, doc)) (List.to_seq (find q))) in
    for _ = 1 to any 4 do if any 2 = 0 then write () else hear () done;
    found
  in
  let observe query =
    let shown = Hashtbl.create 16 and seen = Hashtbl.create 16 in
    let show doc =
      let id = Diff.doc_id doc and at = Option.get (Bson.get_int doc "at") in
      Hunt_unit.check "never as it was before" (at >= Option.value ~default:0 (Hashtbl.find_opt seen id));
      Hashtbl.replace seen id at;
      Hashtbl.replace shown id doc
    in
    let stop =
      Live.observe live ~known:(fun _ -> Queue.is_empty on_their_way) ~read query
        (Observer.by_document
           ~added:(fun doc -> Hunt_unit.check "is new" (not (Hashtbl.mem shown (Diff.doc_id doc))); show doc)
           ~changed:(fun now _ -> show now)
           ~removed:(fun was -> Hunt_unit.check "was there" (Hashtbl.mem shown (Diff.doc_id was)); Hashtbl.remove shown (Diff.doc_id was)))
    in
    (query, shown, stop)
  in
  let views = ref [] in
  for round = 1 to 3000 do
    for _ = 0 to any 4 do write () done;
    if any 3 = 0 && List.length !views < 20 then views := observe (if any 2 = 0 then query else limited) :: !views;
    for _ = 0 to any 5 do hear () done;
    if any 10 = 0 then begin
      while not (Queue.is_empty on_their_way) do hear () done;
      List.iter
        (fun (query, shown, _) ->
          let got = List.sort compare (Hashtbl.fold (fun id doc all -> (id, Bson.to_string doc) :: all) shown []) in
          let expected = List.sort compare (List.map (fun doc -> (Diff.doc_id doc, Bson.to_string doc)) (find query)) in
          if got <> expected then Hunt_unit.check_eq (Printf.sprintf "round %d" round) ~expected ~got)
        !views
    end;
    if any 20 = 0 then begin
      List.iter (fun (_, _, stop) -> stop ()) !views;
      views := []
    end
  done

let%test_unit "one who begins while the news are behind is told nothing twice, and misses nothing [budget 250ms: by chance, and by turns]" = behind ~looked_up:false
let%test_unit "nor where the documents are looked up [budget 250ms: by chance, and by turns]" = behind ~looked_up:true

let%prop "insert then find finds the document" = fun (n : int) ->
  let c = create () in
  let _ = insert c (Bson.doc [ ("v", Bson.int n) ]) in
  count (find c ~selector:(Bson.doc [ ("v", Bson.int n) ]) ()) = 1

let%fixture vals docs =
  List.filter_map (fun x -> match Bson.get x "v" with Some (Bson.Int n) -> Some n | _ -> None) docs

let%test "insertion order is preserved across many inserts" =
  let c = create () in
  List.iter (fun n -> ignore (insert c (Bson.doc [ ("v", Bson.int n) ]))) [ 0; 1; 2; 3; 4 ];
  vals (fetch (find c ())) = [ 0; 1; 2; 3; 4 ]

let%test "find_one and is_empty" =
  let c = create () in
  is_empty (find c ())
  &&
  (let _ = insert c (Bson.doc [ ("v", Bson.int 1) ]) in
   (not (is_empty (find c ())))
   && match find_one c ~selector:(Bson.doc [ ("v", Bson.int 1) ]) () with Some _ -> true | None -> false)

let%fixture all c = vals (fetch (find c ~sort:(Bson.doc [ ("v", Bson.int 1) ]) ()))

let%test "_id point-lookup fast path agrees with the scan (hit, miss, and extra-field cases)" =
  let c = create () in
  let id = insert c (Bson.doc [ ("v", Bson.int 1) ]) in
  let _ = insert c (Bson.doc [ ("v", Bson.int 2) ]) in
  (* hit: a bare {_id} selector finds exactly the one doc *)
  (match find_one c ~selector:(Bson.doc [ ("_id", Bson.str id) ]) () with
   | Some doc -> Bson.get doc "v" = Some (Bson.Int 1)
   | None -> false)
  && count (find c ~selector:(Bson.doc [ ("_id", Bson.str id) ]) ()) = 1
  (* miss: an unknown id finds nothing *)
  && count (find c ~selector:(Bson.doc [ ("_id", Bson.str "deadbeef") ]) ()) = 0
  (* extra field ⇒ NOT a pure point selector ⇒ still scanned and filtered correctly *)
  && count (find c ~selector:(Bson.doc [ ("_id", Bson.str id); ("v", Bson.int 99) ]) ()) = 0
  && count (find c ~selector:(Bson.doc [ ("_id", Bson.str id); ("v", Bson.int 1) ]) ()) = 1
  (* operator-valued _id ⇒ NOT a point selector ⇒ scanned via the matcher *)
  && count (find c ~selector:(Bson.doc [ ("_id", Bson.doc [ ("$exists", Bson.Bool true) ]) ]) ()) = 2

let%test "ensure_index reserves keys already present in the store" =
  let c = create () in
  let _ = insert c (Bson.doc [ ("email", Bson.str "z") ]) in
  ensure_index c ~name:"u2" ~keys:(Bson.doc [ ("email", Bson.int 1) ]) ~unique:true ~sparse:false;
  (try ignore (insert c (Bson.doc [ ("email", Bson.str "z") ])); false with Refused.Refused (11000, _) -> true)

let%test "sparse unique index: docs that omit the field never collide on the missing key; present values stay unique" =
  let c = create () in
  ensure_index c ~name:"uemail" ~keys:(Bson.doc [ ("email", Bson.int 1) ]) ~unique:true ~sparse:true;
  (* several docs with NO email coexist — a NON-sparse unique index would reject the 2nd as a null collision *)
  let _ = insert c (Bson.doc [ ("name", Bson.str "a") ]) in
  let _ = insert c (Bson.doc [ ("name", Bson.str "b") ]) in
  let absent_ok = (try ignore (insert c (Bson.doc [ ("name", Bson.str "c") ])); true with Refused.Refused (11000, _) -> false) in
  (* present values are still unique *)
  let _ = insert c (Bson.doc [ ("email", Bson.str "x") ]) in
  let present_collides = (try ignore (insert c (Bson.doc [ ("email", Bson.str "x") ])); false with Refused.Refused (11000, _) -> true) in
  absent_ok && present_collides

let put t doc =
  commit t (fun s ->
      let doc = with_id t doc in
      match place_of s (id_of doc) with
      | None -> (adding Insert s doc, [ inserted (Docs.next s.docs) doc ], ())
      | Some at ->
        let old = Docs.find s.docs at in
        if Bson.same old doc then (s, [], ())
        else (replacing s at old doc, [ updated at old doc ], ()))

(* the documents a query finds, changed: each as it was, if it was there, and as it is *)
let rewrite t ?insert (q : Observer.query) change =
  commit t (fun s ->
      match (List.of_seq (placed s q), insert) with
      | [], Some insert ->
        let doc = with_id t (insert ()) in
        (adding Upsert s doc, [ inserted (Docs.next s.docs) doc ], [ (None, doc) ])
      | found, _ ->
        let one (s, events, changed) (at, found) =
          let old = Scored.bare found in
          let doc = change old in
          let changed = (Some found, Scored.carry found doc) :: changed in
          if doc == old then (s, events, changed)
          else begin
            Limits.check Update doc;
            (* what was not valid before may stay so *)
            if valid s old then validate s doc;
            (replacing s at old doc, updated at old doc :: events, changed)
          end
        in
        let s, events, changed = List.fold_left one (s, [], []) found in
        (s, List.rev events, List.rev changed))

let modify t ?(upsert = false) ?filters query change =
  let q = prepared (Atomic.get t.state) query in
  let change = Modifier.plain ~vars:{ (Vars.scripted Vars.none) with collation = q.collation } ?filters change in
  if upsert then Modifier.check_upsert q.selector;
  if q.limit <> 1 then Modifier.check_many change;
  let position = if Modifier.positional change then Matcher.position q.selector else fun _ -> None in
  let insert = if upsert then Some (fun () -> Modifier.insert change q.selector) else None in
  rewrite t ?insert q (fun old -> Modifier.apply ?position:(position old) change old)

let%fixture path n = String.concat "." (List.init n (fun _ -> "a"))

(* a document of so many levels, itself included *)
let%fixture levels n = List.fold_left (fun d _ -> Bson.doc [ ("a", d) ]) (Bson.doc [ ("x", one ()) ]) (List.init (n - 1) Fun.id)

let%test_unit "the levels and the bytes of a document" =
  let said what (code, why) f = Hunt_unit.check_raises what (( = ) (Refused.Refused (code, why))) f in
  let c = create () in
  ignore (insert c (levels 180));
  said "inserted" (15, "cannot insert document because it exceeds 180 levels of nesting") (fun () -> insert c (levels 181));
  let update ?upsert selector change = ignore (modify c ?upsert (Backend.query ~selector ~limit:1 ()) change) in
  ignore (insert c (Bson.doc [ ("_id", one ()) ]));
  let me = Bson.doc [ ("_id", one ()) ] and set path v = Bson.doc [ ("$set", Bson.doc [ (path, v) ]) ] in
  update me (set (path 180) (one ()));
  said "updated" (15, "Document exceeds maximum nesting depth of 180") (fun () -> update me (set ("b." ^ path 180) (one ())));
  let text n = Bson.str (String.make n 'x') and most = 16 * 1024 * 1024 in
  (* "t", its type, its length, the zero behind it, the _id, and what is around them *)
  let others = 1 + 2 + 4 + 1 + 9 + 5 in
  update me (Bson.doc [ ("t", text (most - others)) ]);
  said "updated to one byte more" (10334, "Resulting document after update is larger than 16777216") (fun () -> update me (Bson.doc [ ("t", text (most - others + 1)) ]));
  said "inserted with one byte more"
    (10334, "object to insert too large. size in bytes: 16777217, max size: 16777216")
    (fun () -> insert c (Bson.doc [ ("_id", Bson.int 2); ("t", text (most - others + 1)) ]));
  said "not there yet" (10334, "Document to upsert is larger than 16777216") (fun () ->
      update ~upsert:true (Bson.doc [ ("_id", Bson.int 3) ]) (set "t" (text most)));
  Hunt_unit.check_eq "nothing of these is there" ~show:string_of_int ~expected:2 ~got:(count (find c ()))

let%test "modify changes what a query finds, sort and limit included, and tells before and after" =
  let c = create () in
  List.iter (fun n -> ignore (insert c (Bson.doc [ ("v", Bson.int n) ]))) [ 2; 3; 1 ];
  let top = Backend.query ~sort:(Bson.doc [ ("v", Bson.int (-1)) ]) ~limit:2 () in
  let was_and_is = List.map (fun (was, is) -> (vals (Option.to_list was), vals [ is ])) (modify c top (Bson.doc [ ("$inc", Bson.doc [ ("v", Bson.int 10) ]) ])) in
  let same = modify c (Backend.query ~selector:(Bson.doc [ ("v", Bson.int 1) ]) ()) (Bson.doc [ ("$set", Bson.doc [ ("v", Bson.int 1) ]) ]) in
  let made = modify c ~upsert:true (Backend.query ~selector:(Bson.doc [ ("v", Bson.int 9) ]) ()) (Bson.doc [ ("$set", Bson.doc [ ("w", Bson.int 1) ]) ]) in
  was_and_is = [ ([ 3 ], [ 13 ]); ([ 2 ], [ 12 ]) ]
  && (match same with [ (Some was, is) ] -> was == is | _ -> false)
  && (match made with [ (None, is) ] -> vals [ is ] = [ 9 ] | _ -> false)
  && vals (fetch (find c ())) = [ 12; 13; 1; 9 ]

(* {0: [{0: [...]}]}: at each array the path goes on with its number and with its name *)
let%fixture forking n = List.fold_left (fun v _ -> Bson.doc [ ("0", Bson.array [ v ]) ]) (Bson.int 1) (List.init n Fun.id)

let%fixture zeros n = String.concat "." (List.init n (fun _ -> "0"))

let%test_unit "more ways than anyone can try [budget 1s: one after the other they take longer than the universe is old]" =
  let doc = Bson.doc [ ("a", Bson.array [ forking 80 ]) ] in
  let selects n v = Matcher.matches (Matcher.compile (Bson.doc [ ("a." ^ zeros n, Bson.int v) ])) doc in
  Hunt_unit.check "by the names alone, by all numbers, and by some of them" (selects 80 1 && selects 161 1 && selects 120 1);
  Hunt_unit.check "not found" (not (selects 79 1 || selects 162 1 || selects 120 2));
  let c = create () in
  ignore (insert c doc);
  let selector = Bson.doc [ ("a." ^ zeros 100, Bson.int 1) ] in
  ignore (modify c (Backend.query ~selector ()) (Bson.doc [ ("$set", Bson.doc [ ("a.$.b", Bson.int 5) ]) ]));
  Hunt_unit.check "and which element it was" (count (find c ~selector:(Bson.doc [ ("a.b", Bson.int 5) ]) ()) = 1)

let update t ?(multi = false) ?upsert ?filters ?collation selector change =
  List.length (modify t ?upsert ?filters (Backend.query ~selector ~limit:(if multi then 0 else 1) ?collation ()) change)

let%test "update $set mutates the stored document" =
  let c = create () in
  let id = insert c (Bson.doc [ ("v", Bson.int 1) ]) in
  let _ = update c (Bson.doc [ ("_id", Bson.str id) ]) (Bson.doc [ ("$set", Bson.doc [ ("v", Bson.int 2) ]) ]) in
  (match find_one c ~selector:(Bson.doc [ ("_id", Bson.str id) ]) () with
   | Some doc -> Bson.get doc "v" = Some (Bson.Int 2)
   | None -> false)

let%test "new fields come in the order of their names, and numbers in that of their size" =
  let c = create () in
  let one = Bson.int 1 in
  let _ = insert c (Bson.doc [ ("_id", one); ("z", one) ]) in
  (* which a program in JavaScript cannot ask, for its objects have an order of their own for these names *)
  let _ = update c (Bson.doc []) (Bson.doc [ ("$set", Bson.doc [ ("b", one); ("10", one); ("9", one); ("B", one) ]) ]) in
  List.map fst (Bson.fields (List.hd (fetch (find c ())))) = [ "_id"; "z"; "9"; "10"; "B"; "b" ]

let%test "an empty timestamp in a document that is written whole becomes the time, if it is at the top" =
  Calendar.now := (fun () -> 7_000L);
  let empty = Bson.Timestamp { t = 0; i = 0 } in
  let doc = Bson.doc [ ("t", empty); ("in", Bson.doc [ ("t", empty) ]) ] in
  let c = create () in
  let filled () =
    let kept = List.hd (fetch (find c ())) in
    match (Bson.get kept "t", Bson.get kept "in") with
    | Some (Timestamp { t; _ }), Some inner -> if inner = Bson.doc [ ("t", empty) ] then t = 7 else false
    | _ -> false
  in
  let after change = ignore (update c (Bson.doc []) change); filled () in
  let inserted = ignore (insert c doc); filled () in
  let set = after (Bson.doc [ ("$set", doc) ]) in
  let replaced = after doc in
  inserted && (not set) && replaced

let%test "a command has one time of day, however often its expressions ask" =
  let was = !Calendar.now and ms = ref 0L in
  Calendar.now := (fun () -> ms := Int64.succ !ms; !ms);
  let c = create () in
  let _ = insert c (Bson.doc [ ("v", Bson.int 1) ]) in
  let now = Bson.str "$$NOW" in
  let _ = update c (Bson.doc []) (Bson.array [ Bson.doc [ ("$set", Bson.doc [ ("made", now); ("changed", now) ]) ]; Bson.doc [ ("$set", Bson.doc [ ("seen", now) ]) ] ]) in
  Calendar.now := was;
  match fetch (find c ()) with
  | [ doc ] -> ( match List.map (Bson.get doc) [ "made"; "changed"; "seen" ] with [ Some (Date a); Some b; Some c ] -> b = Date a && c = b | _ -> false)
  | _ -> false

let%test "upsert seeds embedded-document equality fields" =
  let c = create () in
  let _ = update c ~upsert:true (Bson.doc [ ("profile", Bson.doc [ ("name", Bson.str "x") ]) ]) (Bson.doc [ ("$set", Bson.doc [ ("ok", Bson.int 1) ]) ]) in
  (match find_one c ~selector:(Bson.doc [ ("profile", Bson.doc [ ("name", Bson.str "x") ]) ]) () with
   | Some doc -> Bson.get doc "ok" = Some (Bson.Int 1)
   | None -> false)

let removing (s, events) (at, old) =
  let old = Scored.bare old in
  ( { s with docs = Docs.remove at s.docs; ids = Entries.remove (key_of s (id_of old)) at s.ids; indexes = move s at ~before:old () },
    removed at old :: events )

let take t query =
  let q = prepared (Atomic.get t.state) query in
  commit t (fun s ->
      let found = List.of_seq (placed s q) in
      let s, events = List.fold_left removing (s, []) found in
      (s, List.rev events, List.map snd found))

let%test "take removes what a query finds and gives it back" =
  let c = create () in
  List.iter (fun n -> ignore (insert c (Bson.doc [ ("v", Bson.int n) ]))) [ 2; 3; 1 ];
  vals (take c (Backend.query ~sort:(Bson.doc [ ("v", Bson.int 1) ]) ~limit:1 ())) = [ 1 ] && vals (fetch (find c ())) = [ 2; 3 ]

let remove ?collation t selector = List.length (take t (Backend.query ~selector ?collation ()))

let%fixture names = [ "a"; "b"; "c" ]

(* and one field that is never an array *)
let%fixture document id =
  let n = if Random.int 4 > 0 then [ ("n", scalar ()) ] else [] in
  Bson.doc ((("_id", id) :: Bson.fields (fields_of (fun () -> value 2) (List.filter (fun _ -> Random.int 4 > 0) names))) @ n)

let%fixture order () = Bson.doc (List.sort_uniq (fun (a, _) (b, _) -> compare a b) (some 2 (fun () -> (pick paths, pick [ up (); down () ]))))

let%fixture query_of_indexes () =
  let number most = if Random.int 3 = 0 then Random.int most else 0 in
  Backend.query ~selector:(selector 2) ~sort:(order ()) ~skip:(number 6) ~limit:(number 9) ()

let%fixture sets () =
  [ [ index [ ("a", up ()) ]; index [ ("b", down ()) ]; index [ ("c", up ()) ] ]; [ index [ ("a", up ()); ("b", down ()) ]; index [ ("c", up ()); ("a", up ()); ("b", up ()) ] ];
    [ index [ ("a.k", up ()); ("a.m", down ()) ]; index [ ("b.k", up ()); ("c", up ()) ] ]; [ index [ ("a.0", up ()) ]; index [ ("b.k.m", up ()); ("_id", down ()) ] ];
    [ index ~sparse:true [ ("a", up ()) ]; index ~sparse:true [ ("b", up ()); ("c", down ()) ] ]; [ index ~sparse:true [ ("a.k", up ()) ]; index ~sparse:true [ ("b.k", down ()) ] ];
    [ index ~partial:(Bson.doc [ ("b", Bson.doc [ ("$gte", Bson.int 2) ]) ]) [ ("a", up ()) ]; index ~partial:(Bson.doc [ ("c", Bson.doc [ ("$exists", Bool true) ]) ]) [ ("c", up ()); ("a.k", up ()) ] ] ]

(* the same for an index of every path, or of some *)
let%fixture only fields = [ ("wildcardProjection", Bson.doc fields) ]

let%fixture wildcards () =
  [ [ index [ ("$**", up ()) ] ]; [ index [ ("$**", down ()) ]; index [ ("a", up ()) ] ]; [ index [ ("a.$**", up ()) ]; index [ ("b.k.$**", down ()) ] ];
    [ index [ ("$**", up ()) ] ~options:(only [ ("a.k", Bson.int 0); ("c", Bson.int 0) ]) ];
    [ index [ ("$**", up ()) ] ~options:(only [ ("a.k", Bson.int 1); ("b", Bson.int 1); ("_id", Bson.int 1) ]) ];
    [ index [ ("n", up ()); ("a.$**", up ()) ]; index [ ("b.$**", down ()); ("n", down ()) ] ]; [ index [ ("n", down ()); ("$**", up ()) ] ~options:(only [ ("n", Bson.int 0) ]) ];
    [ index [ ("a.0.$**", up ()) ]; index [ ("$**", up ()) ] ~partial:(Bson.doc [ ("b", Bson.doc [ ("$exists", Bool true) ]) ]) ] ]

let%fixture write c =
  let one = Bson.doc [ ("_id", Bson.int (Random.int 60)) ] in
  ignore
    (attempt (fun () ->
         match Random.int 5 with
         | 0 -> ignore (remove c one)
         | 1 -> put c (document (Bson.int (Random.int 60)))
         | 2 -> ignore (insert c (document (Bson.int (100 + Random.int 1000))))
         | _ -> ignore (update c ~multi:true (if Random.int 3 = 0 then selector 1 else one) (Bson.doc [ ("$set", Bson.doc [ (pick names, value 2) ]) ]))))

(* others with BURROW_SEED=7 *)
let%fixture seed () = Option.value ~default:3 (Option.bind (Sys.getenv_opt "BURROW_SEED") int_of_string_opt)

let%test_unit "no index changes an answer, nor its order [budget 2500ms: 20,000 queries by chance, each with and without indexes]" =
  Random.init (seed ());
  List.iter
    (fun (documents, rounds, questions) ->
      List.iter
        (fun indexes ->
          for _ = 1 to rounds do
            let c = filled (List.init documents (fun n -> document (Bson.int n))) in
            List.iter (fun index -> ignore (attempt (fun () -> index c))) indexes;
            for _ = 1 to 10 do write c done;
            let bare = filled (fetch (find c ())) in
            for _ = 1 to questions do same_answer c bare (query_of_indexes ()) done
          done)
        ((sets ()) @ (wildcards ())))
    [ (8, 20, 60); (60, 10, 100); (1500, 1, 60) ]

let%test_unit "a window is read again only when it has lost more than was kept behind it" =
  let c = create () in
  let doc n = Bson.doc [ ("_id", Bson.int n); ("n", Bson.int n) ] in
  List.iter (fun n -> ignore (insert c (doc n))) (List.init 100 Fun.id);
  let live, reads, observe = counting c (Backend.query ~sort:(Bson.doc [ ("n", Bson.int 1) ]) ~limit:20 ()) in
  let shown = Hashtbl.create 32 in
  let stop = observe (Observer.by_fields ~added:(fun id _ -> Hashtbl.replace shown id ()) ~changed:(fun _ _ _ -> ()) ~removed:(Hashtbl.remove shown)) in
  let remove n =
    ignore (remove c (Bson.doc [ ("_id", Bson.int n) ]));
    Fanout.publish (Live.fan live) (written (n + 1) ~before:(doc n) n n)
  in
  List.iter remove (List.init 20 Fun.id);
  Hunt_unit.check_eq "still from the first reading" ~expected:1 ~got:!reads;
  remove 20;
  Hunt_unit.check_eq "now it is read" ~expected:2 ~got:!reads;
  Hunt_unit.check_eq "and full" ~expected:20 ~got:(Hashtbl.length shown);
  Hunt_unit.check "with the first ones" (List.for_all (fun n -> Hashtbl.mem shown (string_of_int n)) (List.init 20 (fun n -> n + 21)));
  stop ()

let%prop "insert then remove leaves the collection empty" = fun (n : int) ->
  let c = create () in
  let _ = insert c (Bson.doc [ ("v", Bson.int n) ]) in
  remove c (Bson.doc [ ("v", Bson.int n) ]) = 1 && count (find c ()) = 0

let%test "remove of an empty selector clears the collection" =
  let c = create () in
  List.iter (fun n -> ignore (insert c (Bson.doc [ ("v", Bson.int n) ]))) [ 1; 2; 3 ];
  remove c (Bson.doc []) = 3 && count (find c ()) = 0

let remove_id t id =
  let object_id = match Codec.object_id_bytes id with _ -> [ Bson.Object_id id ] | exception Invalid_argument _ -> [] in
  commit t (fun s ->
      match List.find_map (place_of s) (Bson.String id :: object_id) with
      | None -> (s, [], false)
      | Some at ->
        let s, events = removing (s, []) (at, Docs.find s.docs at) in
        (s, events, true))

let%test "remove_id removes exactly that one document, keeps the rest and their order" =
  let c = create () in
  let a = insert c (Bson.doc [ ("v", Bson.int 1) ]) in
  let _ = insert c (Bson.doc [ ("v", Bson.int 2) ]) in
  let _ = insert c (Bson.doc [ ("v", Bson.int 3) ]) in
  remove_id c a (* present → true *)
  && (not (remove_id c a)) (* already gone → false *)
  && vals (fetch (find c ())) = [ 2; 3 ]

let%test "unique index: insert collision, remove frees the key, update retargets the key" =
  let c = create () in
  ensure_index c ~name:"u" ~keys:(Bson.doc [ ("email", Bson.int 1) ]) ~unique:true ~sparse:false;
  let id_a = insert c (Bson.doc [ ("email", Bson.str "a") ]) in
  let collision = (try ignore (insert c (Bson.doc [ ("email", Bson.str "a") ])); false with Refused.Refused (11000, _) -> true) in
  let _ = remove_id c id_a (* "a" is free again *) in
  let reusable = (try ignore (insert c (Bson.doc [ ("email", Bson.str "a") ])); true with Refused.Refused (11000, _) -> false) in
  let _ = insert c (Bson.doc [ ("email", Bson.str "b") ]) in
  let upd_collide =
    try ignore (update c (Bson.doc [ ("email", Bson.str "b") ]) (Bson.doc [ ("$set", Bson.doc [ ("email", Bson.str "a") ]) ])); false
    with Refused.Refused (11000, _) -> true
  in
  let upd_ok =
    try ignore (update c (Bson.doc [ ("email", Bson.str "b") ]) (Bson.doc [ ("$set", Bson.doc [ ("email", Bson.str "c") ]) ])); true
    with Refused.Refused (11000, _) -> false
  in
  let b_free = (try ignore (insert c (Bson.doc [ ("email", Bson.str "b") ])); true with Refused.Refused (11000, _) -> false) in
  let c_taken = (try ignore (insert c (Bson.doc [ ("email", Bson.str "c") ])); false with Refused.Refused (11000, _) -> true) in
  collision && reusable && upd_collide && upd_ok && b_free && c_taken

(* ---- going back ---------------------------------------------------------------------- *)

let tx_snapshot t = Atomic.get t.state

let tx_restore t before =
  commit t (fun now ->
      let undo (at, (is, was)) =
        if was == Bson.Null then removed at is else if is == Bson.Null then inserted at was else updated at is was
      in
      (* one that was removed and put again has two places, and is gone from one before it is back at the other *)
      let new_ones, others = List.partition (fun (_, (_, was)) -> was == Bson.Null) (Docs.changes now.docs before.docs) in
      ({ before with version = now.version }, List.map undo (new_ones @ others), ()))

(* ---- drafts --------------------------------------------------------------------------- *)

(* [log] is what was written into it, the last first *)
type draft = { original : t; view : t; since : snapshot; log : Live.written list ref }

let draft original =
  let since = Atomic.get original.state and log = ref [] in
  let view = holding since original.gen_id in
  ignore (listen view (fun written -> log := written :: !log));
  { original; view; since; log }

let view d = d.view

exception Conflict

module Places = Map.Make (Int)

let same_rules a b = a.collation == b.collation && a.validator == b.validator && List.equal ( == ) (specs a) (specs b)

(* One change once more, where others may have written meanwhile. [places] has the new ones of documents that are new. *)
let again (s, places, events) (w : Live.written) =
  let at = Option.value ~default:w.place (Places.find_opt w.place places) in
  let is_there old = Docs.find s.docs at == old in
  match (w.before, w.after) with
  | None, Some doc ->
    let place = Docs.next s.docs in
    (placing s doc, Places.add w.place place places, { w with place } :: events)
  | Some old, Some doc when is_there old -> (replacing s at old doc, places, { w with place = at } :: events)
  | Some old, None when is_there old -> (fst (removing (s, []) (at, old)), places, { w with place = at } :: events)
  | _ -> raise Conflict

(* what a draft makes of the collection as it is now, and the changes in their order *)
let onto now d =
  let mine = Atomic.get d.view.state and log = List.rev !(d.log) in
  if now == d.since then (mine, log)
  else if not (same_rules now d.since && same_rules mine d.since) then raise Conflict
  else
    let s, _, events = List.fold_left again (now, Places.empty, []) log in
    (s, List.rev events)

let publish drafts =
  let written = List.filter (fun d -> Atomic.get d.view.state != d.since) drafts in
  let rec all = function
    | [] -> ()
    | d :: rest ->
      Mutex.protect d.original.writing (fun () ->
          let state, events = onto (Atomic.get d.original.state) d in
          all rest;
          become d.original state events)
  in
  (* one order for all, so that two who publish do not wait for each other *)
  match all (List.sort (fun a b -> Int.compare a.original.number b.original.number) written) with
  | () -> List.iter (fun d -> Fanout.pump (Live.fan d.original.live)) written; true
  | exception (Conflict | Refused.Refused _) -> false

let%fixture set_v n = Bson.doc [ ("$set", Bson.doc [ ("v", Bson.int n) ]) ]

let%test "a draft keeps what others have written meanwhile, and gives way where they were first" =
  let c = create () in
  ensure_index c ~name:"v" ~keys:(Bson.doc [ ("v", Bson.int 1) ]) ~unique:true ~sparse:false;
  List.iter (fun n -> ignore (insert c (Bson.doc [ ("v", Bson.int n) ]))) [ 1; 2; 3 ];
  let try_ mine others =
    let draft = draft c in
    mine (view draft);
    others ();
    let published = publish [ draft ] in
    (published, all c)
  in
  let set was is c = ignore (update c (Bson.doc [ ("v", Bson.int was) ]) (set_v is)) in
  let add n c = ignore (insert c (Bson.doc [ ("v", Bson.int n) ])) in
  try_ (fun c -> set 1 10 c; add 20 c) (fun () -> set 3 30 c; add 40 c) = (true, [ 2; 10; 20; 30; 40 ])
  && try_ (fun c -> set 2 5 c; set 10 2 c) (fun () -> add 50 c) = (true, [ 2; 5; 20; 30; 40; 50 ])
  && try_ (set 5 6) (fun () -> set 5 7 c) = (false, [ 2; 7; 20; 30; 40; 50 ])
  && try_ (add 8) (fun () -> add 8 c) = (false, [ 2; 7; 8; 20; 30; 40; 50 ])
  && try_ (set 7 9) (fun () -> ignore (remove c (Bson.doc [ ("v", Bson.int 7) ]))) = (false, [ 2; 8; 20; 30; 40; 50 ])
  && try_ (add 9) (fun () -> set_validator c (Some (Bson.doc [ ("v", Bson.doc [ ("$lt", Bson.int 9) ]) ]))) = (false, [ 2; 8; 20; 30; 40; 50 ])

let overwrite d =
  let one (w : Live.written) = match w.after with Some doc -> put d.original doc | None -> ignore (remove d.original (Bson.Document [ ("_id", w.id) ])) in
  List.iter one (List.rev !(d.log))

let%test "drafts of several collections go together or not at all" =
  let a = create () and b = create () in
  ignore (insert b (Bson.doc [ ("v", Bson.int 1) ]));
  let da = draft a and db = draft b in
  ignore (insert (view da) (Bson.doc [ ("v", Bson.int 1) ]));
  ignore (update (view db) (Bson.doc []) (set_v 2));
  ignore (update b (Bson.doc []) (set_v 3));
  let refused = not (publish [ da; db ]) && all a = [] && all b = [ 3 ] in
  overwrite db;
  refused && all b = [ 2 ]

(* ---- observing ------------------------------------------------------------------------ *)

let watch t f =
  let op before after = match (before, after) with None, _ -> Insert | Some _, Some _ -> Update | Some _, None -> Remove in
  listen t (fun { id; place; before; after; _ } ->
      f { op = op before after; id = Diff.id_to_string id; place; new_doc = after; old_doc = before })

let%test "a document keeps its place, also when it is changed or comes back" =
  let c = create () in
  let told = ref [] in
  let ids = List.map (fun n -> insert c (Bson.doc [ ("v", Bson.int n) ])) [ 5; 6; 7 ] in
  let _ = watch c (fun change -> told := change.place :: !told) in
  let before = tx_snapshot c in
  let _ = update c (Bson.doc [ ("v", Bson.int 6) ]) (Bson.doc [ ("$set", Bson.doc [ ("v", Bson.int 60) ]) ]) in
  let _ = remove_id c (List.nth ids 2) in
  let _ = insert c (Bson.doc [ ("v", Bson.int 8) ]) in
  tx_restore c before;
  let places = List.map (fun (at, x) -> (at, vals [ x ])) (rows (find c ~sort:(Bson.doc [ ("v", Bson.int (-1)) ]) ())) in
  List.rev !told = [ 1; 2; 3; 3; 1; 2 ] && places = [ (2, [ 7 ]); (1, [ 6 ]); (0, [ 5 ]) ]

let%test "a draft: nobody sees it, then all of it is there at once" =
  let c = create () and told = ref [] in
  List.iter (fun n -> ignore (insert c (Bson.doc [ ("v", Bson.int n) ]))) [ 1; 2; 3 ];
  let _ = watch c (fun change -> told := (change.op, change.place) :: !told) in
  let draft = draft c in
  let mine = view draft in
  ignore (insert mine (Bson.doc [ ("v", Bson.int 4) ]));
  ignore (update mine (Bson.doc [ ("v", Bson.int 1) ]) (set_v 10));
  ignore (update mine (Bson.doc [ ("v", Bson.int 10) ]) (set_v 11));
  ignore (remove mine (Bson.doc [ ("v", Bson.int 2) ]));
  ignore (insert mine (Bson.doc [ ("v", Bson.int 5) ]));
  ignore (remove mine (Bson.doc [ ("v", Bson.int 5) ]));
  let before = (all c, !told) in
  before = ([ 1; 2; 3 ], []) && all mine = [ 3; 4; 11 ] && publish [ draft ] && all c = [ 3; 4; 11 ]
  && List.rev !told = [ (Insert, 3); (Update, 0); (Update, 0); (Remove, 1); (Insert, 4); (Remove, 4) ]

let%test "re-entrant removal during a notification is failsafe (no exception)" =
  let c = create () in
  let a = insert c (Bson.doc [ ("k", Bson.int 1) ]) in
  let _b = insert c (Bson.doc [ ("k", Bson.int 1) ]) in
  (* when a is removed, the observer cascades a removal of a sibling that is still in the outer
     remove's snapshot — the old code raised Not_found here; total lookups make it safe. *)
  let h =
    watch c (fun ch ->
        if ch.op = Remove && ch.id = a then ignore (remove c (Bson.doc [ ("k", Bson.int 1) ])))
  in
  let ok = try ignore (remove c (Bson.doc [ ("k", Bson.int 1) ])); true with _ -> false in
  h.stop ();
  ok && count (find c ()) = 0

let on_drained t k = Fanout.on_drained (Live.fan t.live) k

let follow cur ?settled ?alone tell =
  let read asked =
    let q = prepared (state cur) asked in
    fun () -> let s = state cur in (s.version, placed s q)
  in
  let text () = Option.bind (state cur).indexes Indexes.text in
  { stop = Live.observe cur.coll.live ~text ?settled ?alone ~read (Observer.said (state cur).collation cur.asked) tell }

let observe_changes cur ?(added = fun _ _ -> ()) ?(changed = fun _ _ _ -> ()) ?(removed = fun _ -> ()) () =
  follow cur (Observer.by_fields ~added ~changed ~removed)

(* Someone who observes, with all that was told there. Being told of what cannot be is an error. *)
let%fixture by_fields c query =
  let shown = Hashtbl.create 16 and told = ref 0 in
  let known id = if not (Hashtbl.mem shown id) then Hunt_unit.check (id ^ " is known") false in
  let h =
    observe_changes (of_query c query)
      ~added:(fun id doc -> incr told; Hunt_unit.check (id ^ " is new") (not (Hashtbl.mem shown id)); Hashtbl.replace shown id doc)
      ~changed:(fun id set cleared ->
        incr told;
        known id;
        Hashtbl.replace shown id (Diff.merge_doc (Hashtbl.find shown id) ~updated:(Bson.fields set) ~removed:cleared))
      ~removed:(fun id -> incr told; known id; Hashtbl.remove shown id)
      ()
  in
  object method query = query method shown = shown method told = told method stop = h.stop () end

let%fixture state_of_live view = List.sort compare (Hashtbl.fold (fun id doc all -> (id, sorted doc) :: all) view#shown [])

let%test_unit "a document that cannot be sorted is not shown as long as that is so" =
  let c = create () in
  let put id a b = put c (Bson.doc [ ("_id", Bson.int id); ("a", a); ("b", b) ]) in
  List.iter (fun id -> put id (Bson.int id) (Bson.int 0)) [ 1; 2; 3; 4 ];
  let view = by_fields c (Backend.query ~sort:(Bson.doc [ ("a", Bson.int 1); ("b", Bson.int 1) ]) ~limit:3 ()) in
  let shows what ids = Hunt_unit.check_eq what ~expected:ids ~got:(List.map fst (state_of_live view)) in
  shows "all can be" [ "1"; "2"; "3" ];
  put 2 (Bson.array [ Bson.int 1; Bson.int 2 ]) (Bson.array [ Bson.int 1 ]);
  shows "two arrays side by side" [ "1"; "3"; "4" ];
  put 2 (Bson.array [ Bson.int 1; Bson.int 2 ]) (Bson.int 1);
  shows "one is enough of them" [ "1"; "2"; "3" ];
  view#stop;
  let alone = by_fields c (Backend.query ~selector:(Bson.doc [ ("_id", Bson.int 1) ]) ~sort:(Bson.doc [ ("a", Bson.int 1); ("b", Bson.int 1) ]) ()) in
  put 1 (Bson.array [ Bson.int 1 ]) (Bson.array [ Bson.int 1 ]);
  Hunt_unit.check_eq "what is looked up by its _id is not sorted" ~expected:(found c alone#query) ~got:(state_of_live alone);
  alone#stop

let%test_unit "one that raises is told of the rest" =
  let c = create () in
  let told = ref [] in
  let h = observe_changes (find c ~sort:(Bson.doc [ ("n", Bson.int 1) ]) ~limit:1 ()) ~removed:(fun _ -> failwith "no") ~added:(fun id _ -> told := id :: !told) () in
  List.iter (fun n -> ignore (insert c (Bson.doc [ ("_id", Bson.int n); ("n", Bson.int n) ]))) [ 3; 2; 1 ];
  h.stop ();
  Hunt_unit.check_eq "each that came" ~expected:[ "3"; "2"; "1" ] ~got:(List.rev !told)

let%test_unit "an observer may write, observe and stop" =
  let c = create () in
  let inner = ref 0 in
  let stop = ref ignore in
  let h =
    observe_changes (find c ~limit:3 ())
      ~added:(fun id _ ->
        if id = "1" then begin
          ignore (insert c (Bson.doc [ ("_id", Bson.int 2) ]));
          let h = observe_changes (find c ~limit:3 ()) ~added:(fun _ _ -> incr inner) () in
          stop := h.stop
        end;
        if id = "3" then !stop ())
      ()
  in
  List.iter (fun n -> ignore (insert c (Bson.doc [ ("_id", Bson.int n) ]))) [ 1; 3; 4 ];
  Hunt_unit.check_eq "the inner one was told of two" ~expected:2 ~got:!inner;
  h.stop ()

let%test "observe_changes fires added on insert" =
  let c = create () in
  let added = ref 0 in
  let h = observe_changes (find c ()) ~added:(fun _ _ -> incr added) () in
  let _ = insert c (Bson.doc [ ("v", Bson.int 1) ]) in
  h.stop ();
  !added = 1

(* ── windowed observe: sort+limit/skip windows are maintained LIVE ── *)
let%test "windowed observe_changes: a sorted+limited window is maintained live (enter/displace/promote, no leak)" =
  let c = create () in
  let add id s = ignore (insert c (Bson.doc [ ("_id", Bson.str id); ("score", Bson.int s) ])) in
  add "a" 30; add "b" 20; add "k" 10;
  let live = Hashtbl.create 8 in
  let events = ref 0 in
  let h =
    observe_changes (find c ~sort:(Bson.doc [ ("score", Bson.int (-1)) ]) ~limit:3 ())
      ~added:(fun id _ -> Hashtbl.replace live id (); incr events)
      ~removed:(fun id -> Hashtbl.remove live id; incr events)
      ()
  in
  let init_ok = Hashtbl.length live = 3 in
  (* a higher-ranked doc enters → the boundary doc ("k") is displaced; the window stays at 3 *)
  add "d" 40;
  let displaced = Hashtbl.mem live "d" && (not (Hashtbl.mem live "k")) && Hashtbl.length live = 3 in
  (* a doc below the window → membership unchanged *)
  add "e" 5;
  let no_leak = Hashtbl.length live = 3 && not (Hashtbl.mem live "e") in
  (* the top doc drops out by score → it leaves, "k" promotes back in *)
  ignore (update c (Bson.doc [ ("_id", Bson.str "a") ]) (Bson.doc [ ("$set", Bson.doc [ ("score", Bson.int 1) ]) ]));
  let promoted = (not (Hashtbl.mem live "a")) && Hashtbl.mem live "k" && Hashtbl.length live = 3 in
  (* removing a window doc promotes the next-best ("e" beats a=1) *)
  ignore (remove_id c "d");
  let refilled = (not (Hashtbl.mem live "d")) && Hashtbl.mem live "e" && Hashtbl.length live = 3 in
  h.stop ();
  init_ok && displaced && no_leak && promoted && refilled && !events > 0

let%test "windowed observe_changes: a skip window shifts when a doc enters ahead of it" =
  let c = create () in
  let add id s = ignore (insert c (Bson.doc [ ("_id", Bson.str id); ("v", Bson.int s) ])) in
  add "one" 1; add "two" 2; add "three" 3;
  let live = Hashtbl.create 8 in
  let h =
    observe_changes (find c ~sort:(Bson.doc [ ("v", Bson.int 1) ]) ~skip:1 ~limit:2 ())
      ~added:(fun id _ -> Hashtbl.replace live id ())
      ~removed:(fun id -> Hashtbl.remove live id)
      ()
  in
  (* initial window (skip the lowest): two, three *)
  let init_ok = Hashtbl.mem live "two" && Hashtbl.mem live "three" && Hashtbl.length live = 2 in
  (* a new lowest doc shifts the window: skip "zero" → window = one, two ("three" leaves, "one" enters) *)
  add "zero" 0;
  let shifted = Hashtbl.mem live "one" && Hashtbl.mem live "two" && (not (Hashtbl.mem live "three")) && Hashtbl.length live = 2 in
  h.stop ();
  init_ok && shifted

let%test "windowed observe_changes: a PREFIX doc's removal / selector-exit shifts a skip window" =
  (* the skipped prefix interacts with the window: removing (or selector-evicting) a prefix doc pulls
     the first window doc up into the prefix and promotes the next-below-boundary doc in *)
  let c = create () in
  let add id s = ignore (insert c (Bson.doc [ ("_id", Bson.str id); ("v", Bson.int s); ("t", Bson.str "x") ])) in
  add "one" 1; add "two" 2; add "three" 3; add "four" 4; add "five" 5;
  let live = Hashtbl.create 8 in
  let h =
    observe_changes
      (find c ~selector:(Bson.doc [ ("t", Bson.str "x") ]) ~sort:(Bson.doc [ ("v", Bson.int 1) ]) ~skip:1 ~limit:2 ())
      ~added:(fun id _ -> Hashtbl.replace live id ())
      ~removed:(fun id -> Hashtbl.remove live id)
      ()
  in
  (* window = skip "one" → {two, three} *)
  let init_ok = Hashtbl.mem live "two" && Hashtbl.mem live "three" && Hashtbl.length live = 2 in
  (* REMOVE the prefix doc → order two,three,four,five; skip 1 → {three, four} *)
  ignore (remove_id c "one");
  let after_remove = Hashtbl.mem live "three" && Hashtbl.mem live "four" && (not (Hashtbl.mem live "two")) in
  (* move the NEW prefix doc ("two") out of the selector → order three,four,five; skip 1 → {four, five} *)
  ignore (update c (Bson.doc [ ("_id", Bson.str "two") ]) (Bson.doc [ ("$set", Bson.doc [ ("t", Bson.str "y") ]) ]));
  let after_exit = Hashtbl.mem live "four" && Hashtbl.mem live "five" && (not (Hashtbl.mem live "three")) in
  h.stop ();
  init_ok && after_remove && after_exit

let%test "windowed observe_changes: boundary edges — a tie re-evaluates, an update can re-enter, a non-full window admits" =
  let c = create () in
  let add id s = ignore (insert c (Bson.doc [ ("_id", Bson.str id); ("score", Bson.int s) ])) in
  add "a" 30; add "b" 20;
  let live = Hashtbl.create 8 in
  let h =
    observe_changes (find c ~sort:(Bson.doc [ ("score", Bson.int (-1)) ]) ~limit:3 ())
      ~added:(fun id _ -> Hashtbl.replace live id ())
      ~removed:(fun id -> Hashtbl.remove live id)
      ()
  in
  (* the window is NOT full (2 of 3) → even the lowest doc must be admitted (no short-circuit) *)
  add "k" 1;
  let admits = Hashtbl.mem live "k" && Hashtbl.length live = 3 in
  (* a strictly-below doc with a FULL window stays out (the short-circuit path) *)
  add "low" 0;
  let stays_out = (not (Hashtbl.mem live "low")) && Hashtbl.length live = 3 in
  (* a TIE with the boundary ("k" = 1) re-evaluates safely (no corruption, window stays 3) *)
  add "tie" 1;
  let tie_safe = Hashtbl.length live = 3 in
  (* the below-boundary doc UPDATED above the top must enter (the short-circuit must not blind us) *)
  ignore (update c (Bson.doc [ ("_id", Bson.str "low") ]) (Bson.doc [ ("$set", Bson.doc [ ("score", Bson.int 99) ]) ]));
  let re_enters = Hashtbl.mem live "low" && Hashtbl.length live = 3 in
  h.stop ();
  admits && stays_out && tie_safe && re_enters

(* ── multicore: domains hammering one collection stay linearized and uncorrupted ── *)
let%test "multicore: concurrent domain writers + a live observer — exact final state, legal transitions" =
  let c = create () in
  (* per-id transition legality: added → (changed* ) → removed, never out of order, tracked by the
     observer's own view (Adds/Removes balance per id) *)
  let seen : (string, int) Hashtbl.t = Hashtbl.create 64 in
  let illegal = ref 0 in
  let obs_lock = Mutex.create () in
  let on_added id =
    Mutex.lock obs_lock;
    (match Hashtbl.find_opt seen id with
    | Some n when n > 0 -> incr illegal (* added while already present *)
    | _ -> Hashtbl.replace seen id 1);
    Mutex.unlock obs_lock
  in
  let on_removed id =
    Mutex.lock obs_lock;
    (match Hashtbl.find_opt seen id with
    | Some 1 -> Hashtbl.replace seen id 0
    | _ -> incr illegal (* removed while absent *));
    Mutex.unlock obs_lock
  in
  let h = observe_changes (find c ()) ~added:(fun id _ -> on_added id) ~removed:on_removed () in
  let domains =
    List.init 4 (fun w ->
        Domain.spawn (fun () ->
            for k = 0 to 199 do
              let id = Printf.sprintf "w%d-%d" w k in
              ignore (insert c (Bson.doc [ ("_id", Bson.str id); ("v", Bson.int k) ]));
              ignore (update c (Bson.doc [ ("_id", Bson.str id) ]) (Bson.doc [ ("$inc", Bson.doc [ ("v", Bson.int 1) ]) ]));
              if k mod 2 = 0 then ignore (remove_id c id)
            done))
  in
  List.iter Domain.join domains;
  (* one final write from this domain becomes the drainer for anything still queued *)
  let flush = insert c (Bson.doc [ ("_id", Bson.str "flush") ]) in
  ignore (remove_id c flush);
  h.stop ();
  (* exact survivors: per worker the odd k of 0..199 → 100 each → 400 total *)
  let final = count (find c ()) in
  let live_in_view = Hashtbl.fold (fun _ n acc -> acc + n) seen 0 in
  final = 400 && !illegal = 0 && live_in_view = 400

let%test "multicore: concurrent subscribes during a write storm see a complete snapshot+stream view" =
  let c = create () in
  for k = 0 to 49 do
    ignore (insert c (Bson.doc [ ("_id", Bson.str (string_of_int k)) ]))
  done;
  let writer =
    Domain.spawn (fun () ->
        for k = 50 to 299 do
          ignore (insert c (Bson.doc [ ("_id", Bson.str (string_of_int k)) ]))
        done)
  in
  (* subscribe mid-storm: replay + buffered stream must cover every doc exactly (dups impossible at
     this layer: an insert re-delivered after the snapshot diffs to Stayed/no-op, never added twice) *)
  let seen = Hashtbl.create 512 in
  let dup = ref 0 in
  let lk = Mutex.create () in
  let h =
    observe_changes (find c ())
      ~added:(fun id _ ->
        Mutex.lock lk;
        if Hashtbl.mem seen id then incr dup else Hashtbl.replace seen id ();
        Mutex.unlock lk)
      ()
  in
  Domain.join writer;
  (* drain stragglers by becoming the drainer once more *)
  let flush = insert c (Bson.doc [ ("_id", Bson.str "flush") ]) in
  ignore (remove_id c flush);
  h.stop ();
  !dup = 0 && Hashtbl.length seen >= 300 (* all 300 ids seen exactly once (flush may add 1) *)

let observe cur ?(added = fun _ -> ()) ?(changed = fun _ _ -> ()) ?(removed = fun _ -> ()) () =
  follow cur (Observer.by_document ~added ~changed ~removed)

let%fixture by_document c query =
  let shown = Hashtbl.create 16 and told = ref 0 in
  let h =
    observe (of_query c query)
      ~added:(fun doc -> incr told; Hashtbl.replace shown (Diff.doc_id doc) doc)
      ~changed:(fun now was ->
        incr told;
        Hunt_unit.check "as it was" (Bson.same was (Hashtbl.find shown (Diff.doc_id was)));
        Hashtbl.replace shown (Diff.doc_id now) now)
      ~removed:(fun was -> incr told; Hashtbl.remove shown (Diff.doc_id was))
      ()
  in
  object method query = query method shown = shown method told = told method stop = h.stop () end

let%fixture queries () =
  let q = Backend.query in
  let by dir = Bson.doc [ ("n", Bson.int dir) ] in
  [ q (); q ~selector:(Bson.doc [ ("room", Bson.int 1) ]) (); q ~selector:(Bson.doc [ ("room", Bson.int 2) ]) ~fields:(Bson.doc [ ("n", Bson.int 1) ]) ();
    q ~selector:(Bson.doc [ ("n", Bson.doc [ ("$gt", Bson.int 5) ]) ]) (); q ~selector:(Bson.doc [ ("room", Bson.doc [ ("$in", Bson.array [ Bson.int 1; Bson.int 3 ]) ]) ]) ~fields:(Bson.doc [ ("room", Bson.int 0) ]) ();
    q ~sort:(by 1) ~limit:3 (); q ~sort:(by (-1)) ~limit:1 (); q ~selector:(Bson.doc [ ("room", Bson.int 1) ]) ~sort:(by (-1)) ~skip:2 ~limit:4 ();
    q ~sort:(by 1) ~skip:3 (); q ~limit:5 (); q ~skip:4 (); q ~sort:(Bson.doc [ ("$natural", Bson.int (-1)) ]) ~limit:4 (); q ~sort:(by 1) ~skip:2 ~limit:max_int ();
    q ~selector:(Bson.doc [ ("room", Bson.int 2) ]) ~sort:(Bson.doc [ ("n", Bson.int 1); ("m", Bson.int (-1)) ]) ~limit:15 ~fields:(Bson.doc [ ("m", Bson.int 1) ]) ();
    q ~selector:(Bson.doc [ ("$or", Bson.array [ Bson.doc [ ("room", Bson.int 1) ]; Bson.doc [ ("m", Bson.int 2) ] ]) ]) ~sort:(by 1) ~limit:2 ();
    (* as many as there can be, and what is more than an integer when it is added to that *)
    q ~sort:(by 1) ~skip:3 ~limit:max_int (); q ~sort:(by (-1)) ~skip:max_int ~limit:(max_int - 1) (); q ~sort:(by 1) ~limit:max_int () ]

(* how many messages lead from one to the other *)
let%fixture least was now =
  List.length (List.filter (fun (id, _) -> not (List.mem_assoc id now)) was) + List.length (List.filter (fun one -> not (List.mem one was)) now)

let%test_unit "every query shows what a find gives, after every write, and hears no more of it than it has to [budget 2000ms: 1,500 writes under 25 live queries]" =
  let random = Random.State.make [| 11 |] in
  let any n = Random.State.int random n in
  let c = create () in
  let fields () = [ ("room", Bson.int (any 4)); ("n", Bson.int (any 12)); ("m", Bson.int (any 4)) ] in
  let one () = Bson.doc [ ("_id", Bson.int (any 40)) ] in
  let write () =
    match any 10 with
    | 0 | 1 | 2 | 3 -> put c (Bson.doc (("_id", Bson.int (any 40)) :: fields ()))
    | 4 | 5 -> ignore (update c (one ()) (Bson.doc [ ("$set", Bson.doc [ ("n", Bson.int (any 12)) ]) ]))
    | 6 -> ignore (update c (one ()) (Bson.doc [ ("$unset", Bson.doc [ ("m", Bson.int 1) ]) ]))
    | 7 -> ignore (update c ~multi:true (Bson.doc [ ("room", Bson.int (any 4)) ]) (Bson.doc [ ("$inc", Bson.doc [ ("m", Bson.int 1) ]) ]))
    | 8 -> ignore (remove c (one ()))
    | _ ->
      let draft = draft c in
      ignore (remove (view draft) (Bson.doc [ ("n", Bson.int (any 12)) ]));
      for _ = 1 to 3 do put (view draft) (Bson.doc (("_id", Bson.int (any 40)) :: fields ())) done;
      ignore (publish [ draft ])
  in
  let views = ref [] in
  for round = 1 to 1500 do
    if any 5 = 0 && List.length !views < 25 then
      views := (if any 2 = 0 then by_fields else by_document) c (List.nth (queries ()) (any (List.length (queries ())))) :: !views;
    if any 12 = 0 && !views <> [] then begin
      let gone = List.nth !views (any (List.length !views)) in
      gone#stop;
      views := List.filter (( != ) gone) !views
    end;
    let before = List.map (fun v -> v#told := 0; (v, state_of_live v)) !views in
    write ();
    List.iter
      (fun (v, was) ->
        let got = state_of_live v and expected = found c v#query in
        Hunt_unit.check_eq "as few messages as can be" ~expected:(least was got) ~got:!(v#told);
        if got <> expected then
          Hunt_unit.check_eq (Printf.sprintf "round %d, sort %s skip %d limit %d" round (Bson.to_string v#query.sort) v#query.skip v#query.limit) ~expected ~got)
      before
  done;
  List.iter (fun v -> v#stop) !views

let%test_unit "what is undone goes before it comes back, also where it was inserted anew" =
  let c = create () in
  let doc id n = Bson.doc [ ("_id", Bson.int id); ("n", Bson.int n) ] in
  List.iter (put c) [ doc 1 1; doc 2 2 ];
  let views = [ by_fields c (Backend.query ()); by_document c (Backend.query ~limit:2 ()) ] in
  let before = tx_snapshot c in
  ignore (remove c (Bson.doc [ ("_id", Bson.int 1) ]));
  put c (doc 1 7);
  put c (doc 3 3);
  tx_restore c before;
  List.iter (fun v -> Hunt_unit.check_eq "as it was" ~expected:(found c v#query) ~got:(state_of_live v); v#stop) views

let observe_count t ?collation selector tell =
  let counter = Observer.counter ?collation selector tell in
  let cur = of_query t counter.asked in
  let alone () = let s = state cur in counter.begin_with (counted s cur.query.selector); (s.version, Seq.empty) in
  follow cur ~settled:counter.settled ~alone counter.move

(* ---- pipelines ----------------------------------------------------------------------------- *)

(* The collation is one for all that a pipeline reads, whatever the default of another collection is. *)
let aggregate ?others ?collation t stages =
  let vars = { (Vars.within (Atomic.get t.state).collation (Vars.scripted (Vars.make ?collation []))) with said = true } in
  (* no other one has such a name *)
  let itself = "\000" in
  let pipeline = Aggregate.compile ~vars ~indexes:(indexes t) ~from:itself stages in
  let over host ?conditions ?into ~vars coll pipeline =
    let first, rest = Aggregate.split ~host ?conditions pipeline and s = Atomic.get coll.state in
    let query = Backend.query ~selector:first.selector ~sort:first.sort ~skip:first.skip ?limit:first.limit () in
    let query = { (Observer.query ~vars ?collation:s.collation query) with scored = Aggregate.scored rest } in
    Aggregate.run ~host ?into rest (Seq.map snd (placed s query))
  in
  let named name = if name = itself then Some t else Option.map (fun other -> other name) others in
  let rec host : Aggregate.host =
    { run =
        (fun ~vars name ->
          match named name with
          | Some coll -> fun ?asked conditions stages out -> ignore (over host ~conditions ~into:out ~vars coll (Aggregate.part ?asked ~vars stages))
          | None -> Aggregate.nobody.run ~vars name);
      by_value = Aggregate.nobody.by_value;
      indexes = (fun name -> Option.fold ~none:[] ~some:(fun coll -> Key.id_in (Atomic.get coll.state).collation :: indexes coll) (named name));
      view = Fun.const [];
      pace = None }
  in
  let docs = lazy (over host ~vars t pipeline) in
  match Aggregate.output pipeline with
  | None -> Lazy.force docs
  | Some o ->
    let target =
      match others with
      | Some other when o.db = None -> other o.into
      | _ -> Refused.refuse 40601 "there is no collection %S to write to here" o.into
    in
    let insert_all target = List.iter (fun d -> ignore (insert target d)) in
    let update target selector change =
      let change = Option.fold ~none:Fun.id ~some:(fun change before -> Modifier.apply (Lazy.force change) before) change in
      rewrite target { (Observer.plain (Backend.query ~limit:1 ())) with selector } change <> []
    in
    let write_into target =
      match o.how with
      | Anew (Some _) -> Refused.refuse 72 "there are no time series here"
      | Anew None -> let docs = Lazy.force docs in ignore (remove target (Document [])); insert_all target docs
      | Merged merging ->
        let collation = (Atomic.get target.state).collation in
        let into = Output.merge_into { collation; indexes = indexes target; insert = (fun d -> insert_all target [ d ]); update = update target } merging in
        Output.write into (Lazy.force docs)
    in
    let rec write () =
      let d = draft target in
      write_into d.view;
      if not (publish [ d ]) then write ()
    in
    write ();
    []
