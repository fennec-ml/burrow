(* Who hears of a database by nothing but its change stream can have a copy of it. Here several programs write at once, alone and in transactions,
   and drop and rename what the others write to, and the one who copies is cut off again and again. In the end he has what there is. *)

let is_among r l = List.nth l (Random.State.int r (List.length l))
let number = Random.State.int
let rec times n f = if n > 0 then begin f (); times (n - 1) f end

(* ---- what is written ------------------------------------------------------------------------------------- *)

let rec value r depth : Bson.t =
  match number r (if depth = 0 then 3 else 5) with
  | 0 -> i (number r 5)
  | 1 -> s (is_among r [ "x"; "a text"; "a longer text of which much stays as it is" ])
  | 2 -> Null
  | 3 -> Bson.array (List.init (number r 5) (fun _ -> value r (depth - 1)))
  | _ -> d (some_of r [ "x"; "y"; "0"; "2" ] (depth - 1))

and some_of r names depth = List.filter_map (fun name -> if number r 2 = 0 then Some (name, value r depth) else None) names

let fields r = ("n", i (number r 5)) :: some_of r [ "a"; "o"; "x"; "0" ] 2
let path r = is_among r [ "n"; "a"; "a.0"; "a.2"; "a.4"; "a.1.x"; "a.0.y.1"; "o"; "o.x"; "o.y"; "o.0"; "o.y.0"; "o.2.x"; "x"; "x.1.y"; "0" ]

let change r =
  let one op v = d [ (op, d [ (path r, v) ]) ] in
  match number r 12 with
  | 0 | 1 | 2 -> set (List.init (1 + number r 3) (fun _ -> (path r, value r 1)))
  | 3 -> one "$unset" (i 1)
  | 4 -> one "$inc" (i 1)
  | 5 -> one "$push" (value r 1)
  | 6 -> one "$push" (d [ ("$each", Bson.array [ value r 1; value r 0 ]); ("$position", i (number r 3)); ("$slice", i (number r 5 - 2)) ])
  | 7 -> one "$pop" (i (is_among r [ 1; -1 ]))
  | 8 -> one "$pull" (value r 0)
  | 9 -> one "$rename" (s (path r))
  | 10 -> Bson.array [ d [ ("$set", d (fields r)) ]; d [ ("$unset", s (path r)) ] ]
  | _ -> d (fields r)

let collections = [ "a"; "b"; "c" ]

(* Much of it is refused, for there is no such collection, or no array, or somebody else has just written the same. *)
let tried f = try f () with Query.Refused.Refused _ | Burrow_db.Driver.Try_again _ -> ()

let write r way ~db =
  let name = s (is_among r collections) and id () = d [ ("_id", i (number r 20)) ] in
  let command =
    match number r 10 with
    | 0 | 1 | 2 -> [ ("insert", name); ("documents", Bson.array (List.init (1 + number r 3) (fun _ -> d (Bson.fields (id ()) @ fields r)))); ("ordered", Bson.bool false) ]
    | 3 | 4 | 5 | 6 ->
      let u = change r in
      let many = number r 4 = 0 && match u with Document ((op, _) :: _) -> op.[0] = '$' | _ -> true in
      let q = if many then d [ ("n", d [ ("$gt", i (number r 5)) ]) ] else id () in
      [ ("update", name); ("updates", Bson.array [ d [ ("q", q); ("u", u); ("multi", Bson.bool many); ("upsert", Bson.bool (number r 3 = 0 && not many)) ] ]) ]
    | 7 -> [ ("delete", name); ("deletes", Bson.array [ d [ ("q", id ()); ("limit", i 1) ]; d [ ("q", d [ ("n", i (number r 9)) ]); ("limit", i 0) ] ]) ]
    | 8 -> [ ("findAndModify", name); ("query", id ()); (if number r 3 = 0 then ("remove", Bson.bool true) else ("update", change r)) ]
    | _ -> [ ("find", name) ]
  in
  ignore (Client.ask way Plain ~db command)

let in_transaction r client ~dbs =
  let tx = Client.begin_ client in
  match times (1 + number r 5) (fun () -> write r (Client.within tx) ~db:(is_among r dbs)) with
  | () -> if number r 4 = 0 then Client.abort tx else ignore (Client.commit tx)
  | exception e -> Client.abort tx; raise e

let of_all r client ~db =
  let run command = ignore (Client.run client ~db command) and name () = is_among r collections in
  let full name = s (db ^ "." ^ name) in
  match number r 8 with
  | 0 | 1 -> run [ ("drop", s (name ())) ]
  | 2 | 3 | 4 ->
    ignore (Client.run client ~db:"admin" [ ("renameCollection", full (name ())); ("to", full (name ())); ("dropTarget", Bson.bool (number r 3 > 0)) ])
  | 5 | 6 -> run [ ("create", s (name ())) ]
  | _ -> run [ ("dropDatabase", i 1) ]

let writer r client ~dbs () =
  times 150 (fun () ->
      tried (fun () ->
          match number r 30 with
          | 0 -> of_all r client ~db:(is_among r dbs)
          | n when n < 8 -> in_transaction r client ~dbs
          | _ -> write r (Client.any client) ~db:(is_among r dbs)))

(* ---- the copy ---------------------------------------------------------------------------------------------- *)

(* the documents of each collection by their ids, and the collections by the names of their databases and their own *)
type copy = (string * string, (string, Bson.t) Hashtbl.t) Hashtbl.t

let get e name = Option.value ~default:Bson.Null (Bson.get e name)
let key id = Bson.to_string id
let collection (copy : copy) ns = match Hashtbl.find_opt copy ns with Some c -> c | None -> let c = Hashtbl.create 16 in Hashtbl.replace copy ns c; c
let named ns = let part name = Option.value ~default:"" (Bson.get_string ns name) in (part "db", part "coll")

(* with nothing but what the event says *)
let changed description doc =
  let fields name = Bson.fields (get description name) and all name = match get description name with Array l -> l | _ -> [] in
  let shorter part = (Option.get (Bson.get_string part "field"), d [ ("$each", Bson.array []); ("$slice", get part "newSize") ]) in
  let gone = function Bson.String path -> (path, i 1) | _ -> fail "a path is no text" in
  let changes = [ ("$push", List.map shorter (all "truncatedArrays")); ("$unset", List.map gone (all "removedFields")); ("$set", fields "updatedFields") ] in
  List.fold_left (fun doc (op, on) -> if on = [] then doc else Query.Modifier.(apply (compile (d [ (op, d on) ])) doc)) doc changes

let apply (copy : copy) e =
  let ns = named (get e "ns") and full = get e "fullDocument" and id = key (get (get e "documentKey") "_id") in
  let there () = match Hashtbl.find_opt (collection copy ns) id with Some doc -> doc | None -> fail (Bson.to_string e ^ " is about something that is not there") in
  let put doc = Hashtbl.replace (collection copy ns) id doc in
  match Bson.get_string e "operationType" with
  | Some "insert" -> check (Bson.to_string e ^ " is new") (not (Hashtbl.mem (collection copy ns) id)); put full
  | Some "replace" -> ignore (there ()); put full
  | Some "update" -> put (changed (get e "updateDescription") (there ()))
  | Some "delete" -> ignore (there ()); Hashtbl.remove (collection copy ns) id
  | Some "drop" -> Hashtbl.remove copy ns
  | Some "rename" -> let was = collection copy ns in Hashtbl.remove copy ns; Hashtbl.replace copy (named (get e "to")) was
  | Some "dropDatabase" -> check "its collections went before it" (Hashtbl.fold (fun (db, _) c n -> if db = fst ns then n + Hashtbl.length c else n) copy 0 = 0)
  | Some "invalidate" -> ()
  | _ -> fail (Bson.to_string e)

type scope = Whole of string list | Database of string

let open_ r client scope from =
  let options whole = d [ ("$changeStream", d (whole @ from)) ] in
  let db, pipeline =
    match scope with
    | Whole dbs -> ("admin", [ options [ ("allChangesForCluster", Bson.bool true) ]; d [ ("$match", d [ ("ns.db", d [ ("$in", Bson.array (List.map s dbs)) ]) ]) ] ])
    | Database db -> (db, [ options [] ])
  in
  let command = [ ("aggregate", i 1); ("pipeline", Bson.array pipeline); ("cursor", d [ ("batchSize", i (number r 4)) ]) ] in
  (db, Client.ask_there (Client.any client) News ~db command)

let rec first n = function e :: rest when n > 0 -> e :: first (n - 1) rest | _ -> []

(* Until so many databases have said that this is all. Who is cut off has done some of what he was sent last, and goes on behind that. *)
let follow r client scope ~databases ~opened copy =
  let is_all () = Hashtbl.fold (fun (_, name) _ n -> if name = "end" then n + 1 else n) copy 0 = databases in
  (* a stream of the whole deployment does not end with a database, and behind such an end only one of them goes on *)
  let ways = match scope with Whole _ -> [ "startAfter"; "resumeAfter" ] | Database _ -> [ "startAfter" ] in
  let rec from where =
    let db, answer = open_ r client scope where in
    if where = [] then opened ();
    go ~db "firstBatch" answer ~before:(List.map snd where) ~batches:(number r 20)
  and go ~db name (answer, rest) ~before ~batches =
    let id, events, coll = Client.cursor answer name in
    let cut = batches <= 0 && before <> [] in
    let mine = if cut then first (number r (List.length events + 1)) events else events in
    List.iter (apply copy) mine;
    let token =
      match List.rev mine with
      | _ when List.compare_lengths mine events = 0 -> [ get (get answer "cursor") "postBatchResumeToken" ]
      | last :: _ -> [ get last "_id" ]
      | [] -> before
    in
    let again () = from (List.map (fun token -> (is_among r ways, token)) token) in
    match rest with
    | _ when is_all () -> Option.iter Client.leave rest
    | None -> again ()
    | Some way when cut -> Client.leave way; again ()
    | Some way ->
      let more = [ ("getMore", Bson.Int64 id); ("collection", s coll); ("batchSize", i (1 + number r 40)); ("maxTimeMS", i (1 + number r 30)) ] in
      go ~db "nextBatch" (Client.ask_there way News ~db more) ~before:token ~batches:(batches - 1)
  in
  from []

(* ---- both --------------------------------------------------------------------------------------------------- *)

(* The names of the fields in their order: an event does not say where a new one stands. *)
let rec in_order : Bson.t -> Bson.t = function
  | Document fields -> Document (List.sort compare (List.map (fun (name, v) -> (name, in_order v)) fields))
  | Array l -> Array (List.map in_order l)
  | v -> v

let shown docs = String.concat "\n" (List.sort compare (List.map (fun doc -> Bson.to_string (in_order doc)) docs))
let copied (copy : copy) ns = match Hashtbl.find_opt copy ns with Some c -> List.of_seq (Hashtbl.to_seq_values c) | None -> []

let seed = Option.value ~default:1 (Option.bind (Sys.getenv_opt "BURROW_SEED") int_of_string_opt)

let%test_unit "a copy that is made from a change stream alone [budget 90s: it starts a mongod]" =
  on_both ~seconds:60. (fun t ->
      let r n = Random.State.make [| seed; n |] and client () = Client.connect ~sw:t.sw t.uri in
      let dbs = [ t.name; t.name ^ "-too" ] in
      let whole = Hashtbl.create 8 and one = Hashtbl.create 8 and opened = Eio.Semaphore.make 0 in
      let follow n scope ~databases copy () = follow (r n) (client ()) scope ~databases ~opened:(fun () -> Eio.Semaphore.release opened) copy in
      let write () =
        times 2 (fun () -> Eio.Semaphore.acquire opened);
        Eio.Fiber.all (List.init 4 (fun n -> writer (r n) (client ()) ~dbs));
        List.iter (fun db -> ignore (Client.run t.client ~db [ ("insert", s "end"); ("documents", Bson.array [ d [ ("_id", i 0) ] ]) ])) dbs
      in
      Eio.Fiber.all [ write; follow 10 (Whole dbs) ~databases:2 whole; follow 11 (Database t.name) ~databases:1 one ];
      let same copy db name =
        let there = Client.all (Client.any t.client) Read ~db [ ("find", s name) ] in
        check_eq (db ^ "." ^ name) ~show:Fun.id ~expected:(shown there) ~got:(shown (copied copy (db, name)))
      in
      List.iter (fun name -> List.iter (fun db -> same whole db name) dbs; same one t.name name) collections)

let () = exit (run ())
