(* Indexes whose making is interrupted, or which several processes make at once. In the end each document is in them once. *)
open Hunt_unit
open Burrow_core
module Engine = Burrow.Engine

let () = Burrow_text.install ()
let d = Bson.doc
let spec ?options name field kind = Query.Key.spec ~name ?options (d [ (field, kind) ])
let of_two = [ ("wildcardProjection", d [ ("n", Bson.int 1); ("a", Bson.int 1) ]) ]

let kinds =
  [ spec "plain" "n" (Bson.int 1); spec "all" "$**" (Bson.int 1); spec "words" "a" (Bson.str "text"); spec "columns" "$**" (Bson.str "columnstore") ~options:of_two ]

let named name = List.find (fun (spec : Query.Key.spec) -> spec.name = name) kinds
let drinks = [| "tea"; "coffee"; "water"; "milk"; "juice" |]
let doc n = d [ ("_id", Bson.int n); ("n", Bson.int (n mod 100)); ("a", Bson.str (Printf.sprintf "%s and %s" drinks.(n mod 5) drinks.(n / 5 mod 5))) ]
let many = 2500
let of_id n = d [ ("_id", Bson.int n) ]
let is_begun c = Engine.index_names ~unfinished:true c <> Engine.index_names c

(* what a check says, and what is found by a word *)
let right what engine c =
  check (what ^ ": it is as it should be") (Burrow.Check.is_sound (Engine.check engine c));
  if List.mem "words" (Engine.index_names c) then begin
    let ids docs = List.sort compare (List.filter_map (fun doc -> Bson.get_int doc "_id") docs) in
    let has_tea doc = List.mem "tea" (String.split_on_char ' ' (Option.get (Bson.get_string doc "a"))) in
    let expected = ids (List.filter has_tea (Engine.find engine c (d []))) and search = d [ ("$text", d [ ("$search", Bson.str "tea") ]) ] in
    check_eq (what ^ ": counted") ~show:string_of_int ~expected:(List.length expected) ~got:(Engine.count engine c search);
    check (what ^ ": each is found once") (ids (Engine.find engine c search) = expected)
  end

(* [f] gets the path of a file by its name *)
let in_directory f =
  let dir = Filename.temp_dir "burrow" "" in
  Fun.protect (fun () -> f (Filename.concat dir)) ~finally:(fun () -> ignore (Sys.command ("rm -r " ^ Filename.quote dir)))

let opened dir f =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let engine = Engine.open_ ~sw ~durability:No_sync dir in
  let result = f engine (Engine.collection engine "t") in
  Engine.close engine;
  result

let filled dir = opened dir (fun engine c -> ignore (Engine.insert_many engine c (List.init many doc)))

(* the number of the last commit *)
let newest engine =
  let tx = Engine.begin_txn ~snapshot:true engine in
  Fun.protect (fun () -> Engine.moment tx) ~finally:(fun () -> Engine.abort_txn engine tx)

(* Called at each step of something, it calls [f n] at the first one after the [n]th commit from now on. *)
let after_commits engine f =
  let last = ref (newest engine) and n = ref 0 in
  fun () -> if newest engine > !last then begin last := newest engine; incr n; f !n end

let%test_unit "one that was interrupted, wherever that was, is right in the end" =
  in_directory @@ fun place ->
  filled (place "one");
  let interrupted (spec : Query.Key.spec) =
    opened (place "one") @@ fun engine c ->
    let copies = ref [] in
    (* what a process leaves that ends here *)
    let copy n =
      if is_begun c then begin
        let name = Printf.sprintf "%s after %d" spec.name n in
        Engine.backup engine (place name);
        copies := name :: !copies
      end
    in
    Burrow.Turns.taking (after_commits engine copy) (fun () -> Engine.create_indexes engine c [ spec ]);
    right spec.name engine c;
    !copies
  in
  let go_on copy = opened (place copy) @@ fun engine c -> Engine.create_indexes engine c kinds; right copy engine c in
  let copies = List.concat_map interrupted kinds in
  check "one of each when it has just begun, and others" (List.length copies > List.length kinds);
  List.iter go_on copies

(* ---- several processes, which are this program once more --------------------------------------------------------------- *)

(* A busy machine can take a minute to start a program. Nobody waits longer than it takes, so this is only for what never comes. *)
let patience = 120.

let rec wait_for ?(limit = Unix.gettimeofday () +. patience) what is_so =
  if not (is_so ()) then if Unix.gettimeofday () > limit then fail ("it takes too long: " ^ what) else begin Unix.sleepf 0.0005; wait_for ~limit what is_so end

let tell place what = close_out (open_out (place what))
let hear place what = wait_for what (fun () -> Sys.file_exists (place what))

(* Whoever stops may be in the middle of a write, and then the other one waits for it, too. *)
let let_it_go_on place ~until =
  let limit = Unix.gettimeofday () +. 0.3 in
  while (not (Sys.file_exists (place until))) && Unix.gettimeofday () < limit do Unix.sleepf 0.0005 done

let change engine c =
  let n = Random.int (2 * many) in
  match Random.int 3 with
  | 0 -> ignore (Engine.remove engine c (of_id n))
  | 1 -> ignore (Engine.update engine c ~multi:false ~upsert:true (of_id n) (d (List.tl (Bson.fields (doc (Random.int many))))))
  | _ -> ignore (Engine.update engine c ~multi:false ~upsert:false (of_id n) (d [ ("$set", d [ ("a", Bson.str drinks.(Random.int 5)) ]) ]))

let make_and_change engine c =
  let is_made = ref false in
  let step () = if Random.int 10 = 0 then Eio_unix.sleep (Random.float 0.002) else Eio.Fiber.yield () in
  Eio.Fiber.both
    (fun () -> Burrow.Turns.taking step (fun () -> Engine.create_indexes engine c kinds); is_made := true)
    (fun () -> while not !is_made do if Random.bool () then change engine c; Eio_unix.sleep (Random.float 0.003) done)

(* It comes when another one has begun, and stops after so many commits of its own until that one is through. *)
let come_second place name ~writes ~stops engine c =
  tell place "open";
  hear place "begun";
  if writes then ignore (Engine.insert engine (Engine.collection engine "other") (doc 1));
  tell place "ready";
  hear place "your turn";
  let stop n = if n = stops then begin tell place "my turn is over"; let_it_go_on place ~until:"through" end in
  Burrow.Turns.taking (after_commits engine stop) (fun () -> Engine.create_indexes engine c [ named name ]);
  if Engine.index_names c <> [ name ] then failwith "it is said to be there, and is not";
  tell place "my turn is over"

(* It opens the database, which goes on with what is not finished there, and its switch is over after so many turns. *)
let look dir ~turns =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  ignore (Engine.open_ ~sw ~durability:No_sync dir);
  for _ = 1 to turns do Eio.Fiber.yield () done

(* It wants one that another process has begun since it opened the database, and its time is over after so many steps. *)
let give_up place name ~turns engine c =
  tell place "open";
  hear place "begun";
  let left = ref turns in
  let step () = decr left; if !left < 0 then Query.Refused.refuse 50 "operation exceeded time limit" else Eio.Fiber.yield () in
  match Burrow.Turns.taking step (fun () -> Engine.create_indexes engine c [ named name ]) with
  | () -> if Engine.index_names c <> [ name ] then failwith "it is said to be there, and is not"
  | exception Query.Refused.Refused (50, _) -> ()

(* Something else fails in the middle of it, when several have just written together. *)
let fail_beside_others dir =
  let failing sw =
    let engine = Engine.open_ ~sw ~durability:No_sync dir in
    let c = Engine.collection engine "t" and is_made = ref false in
    let insert n () = ignore (Engine.insert engine c (doc (many + n))) in
    (* they come while somebody else has the lock *)
    let rec others n =
      let tx = Engine.begin_txn engine in
      Eio.Fiber.both (fun () -> Eio.Fiber.all (List.init 5 (fun k -> insert (n + k)))) (fun () -> Eio.Fiber.yield (); Engine.commit_txn engine tx);
      if is_begun c then Eio.Switch.fail sw Exit else if not !is_made then others (n + 5)
    in
    Eio.Fiber.both (fun () -> Burrow.Turns.taking Eio.Fiber.yield (fun () -> Engine.create_indexes engine c kinds); is_made := true) (fun () -> others 0)
  in
  match Eio_main.run (fun _ -> Eio.Switch.run failing) with () -> failwith "it was made before" | exception Exit -> ()

let () =
  match Option.map (String.split_on_char ':') (Sys.getenv_opt "BURROW_BUILDS") with
  | Some (dir :: what) ->
    let place = Filename.concat dir in
    let one = place "one" in
    (match what with
     | [ "make"; seed ] -> Random.init (int_of_string seed); opened one make_and_change
     | [ "second"; name; writes; stops ] -> opened one (come_second place name ~writes:(writes = "writes") ~stops:(int_of_string stops))
     | [ "look"; turns ] -> look one ~turns:(int_of_string turns)
     | [ "give up"; name; turns ] -> opened one (give_up place name ~turns:(int_of_string turns))
     | _ -> fail_beside_others one);
    exit 0
  | _ -> ()

let spawn place what =
  let env = Array.append (Unix.environment ()) [| Printf.sprintf "BURROW_BUILDS=%s:%s" (Filename.dirname (place "one")) what |] in
  Unix.create_process_env Sys.executable_name [| Sys.executable_name |] env Unix.stdin Unix.stdout Unix.stderr

let rec ended how pid = try Unix.waitpid how pid with Unix.Unix_error (EINTR, _, _) -> ended how pid
let kill pid = Unix.kill pid Sys.sigkill; ignore (ended [] pid)

let ends_well pid =
  let status = ref None in
  let has_ended () = match ended [ WNOHANG ] pid with 0, _ -> false | _, its -> status := Some its; true in
  (try wait_for "its end" has_ended with e -> kill pid; raise e);
  check "it ended well" (!status = Some (WEXITED 0))

(* The first one is in the middle, after so many commits, while the second one begins, and that one in the middle while the first one goes on. If somebody
   else [writes], the first one finds that out, and looks at each document by itself from then on. *)
let%test_unit "two processes make the same one, and either is in the middle while the other goes on" =
  let one name ~writes ~first ~second =
    let what = Printf.sprintf "%s after %d and %d%s" name first second (if writes then ", and others write" else "") in
    in_directory @@ fun place ->
    filled (place "one");
    let other = spawn place (Printf.sprintf "second:%s:%s:%d" name (if writes then "writes" else "") second) in
    match
      opened (place "one") @@ fun engine c ->
      hear place "open";
      let step = ref ignore in
      let stop n = if n = first then begin tell place "your turn"; let_it_go_on place ~until:"my turn is over" end in
      let begin_ () = if is_begun c then begin tell place "begun"; let_it_go_on place ~until:"ready"; step := after_commits engine stop end in
      step := begin_;
      Burrow.Turns.taking (fun () -> !step ()) (fun () -> Engine.create_indexes engine c [ named name ]);
      List.iter (tell place) [ "begun"; "your turn"; "through" ];
      ends_well other;
      check (what ^ ": it is there") (Engine.index_names c = [ name ]);
      right what engine c
    with
    | () -> ()
    | exception e -> (try kill other with Unix.Unix_error _ -> ()); raise e
  in
  let each (spec : Query.Key.spec) =
    List.iter (fun writes -> List.iter (fun (first, second) -> one spec.name ~writes ~first ~second) [ (1, 1); (1, 2); (2, 1); (2, 3); (1, 1000) ]) [ false; true ]
  in
  List.iter each kinds

let%test_unit "several processes make all of them while they write, and some are killed" =
  for seed = 1 to 8 do
    in_directory @@ fun place ->
    Random.init seed;
    filled (place "one");
    let processes = List.init 3 (fun k -> spawn place (Printf.sprintf "make:%d" ((10 * seed) + k))) in
    let killed, others = List.partition (fun _ -> Random.int 3 = 0) processes in
    Unix.sleepf (Random.float 0.15);
    List.iter kill killed;
    List.iter ends_well others;
    opened (place "one") (fun engine c -> Engine.create_indexes engine c kinds; right (Printf.sprintf "seed %d" seed) engine c)
  done

(* Whoever opens the database goes on with what is not finished, for the one that has begun it may be gone. It may be at it as well. *)
let%test_unit "one that another process makes does not go with whoever only looks, or has no more time" =
  let made_beside name what ~before ~begun =
    in_directory @@ fun place ->
    filled (place "one");
    opened (place "one") @@ fun engine c ->
    let other = before place and was_there = ref false in
    let step () = if is_begun c && not !was_there then begin was_there := true; begun place other end in
    Burrow.Turns.taking step (fun () -> Engine.create_indexes engine c [ named name ]);
    check (what ^ ": it was there in the middle") !was_there;
    check (what ^ ": it is made") (Engine.index_names c = [ name ]);
    right what engine c
  in
  let one turns (spec : Query.Key.spec) =
    let look = Printf.sprintf "look:%d" turns and give_up = Printf.sprintf "give up:%s:%d" spec.name turns in
    made_beside spec.name (look ^ ", " ^ spec.name) ~before:ignore ~begun:(fun place () -> ends_well (spawn place look));
    made_beside spec.name give_up ~before:(fun place -> let other = spawn place give_up in hear place "open"; other)
      ~begun:(fun place other -> tell place "begun"; ends_well other)
  in
  List.iter (fun turns -> List.iter (one turns) kinds) [ 0; 1; 2; 4; 8 ]

let%test_unit "a program ends that fails while it makes one, and the next goes on" =
  in_directory @@ fun place ->
  filled (place "one");
  ends_well (spawn place "fail");
  opened (place "one") (fun engine c -> Engine.create_indexes engine c kinds; right "in the end" engine c)
