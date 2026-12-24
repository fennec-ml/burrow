(* A program works on while the servers of its cluster fail one after another. It must not notice: nothing is lost, nothing is done
   twice, and no live query misses anything. *)

open Support
open Burrow_db

let one name = d [ ("_id", s name) ]
let more n = d [ ("$inc", d [ ("n", i n) ]) ]
let number c name = Option.value ~default:0 (Option.bind (find_one c (Backend.query ~selector:(one name) ())) (fun d -> Bson.get_int d "n"))
let ids docs = List.sort String.compare (List.filter_map (fun d -> Bson.get_string d "_id") docs)

let%test_unit "the primary steps down, is killed, and hangs" =
  need_mongod ();
  within ~seconds:180. @@ fun _ ->
  let cluster = Cluster.start () in
  Fun.protect ~finally:(fun () -> Cluster.stop cluster) @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let db = connect ~sw (Cluster.uri cluster "shop") in
  let log = collection db "log" and counters = collection db "counters" and accounts = collection db "accounts" in
  ignore (insert counters (one "all"));
  ignore (insert_many accounts (List.init 10 (fun n -> d [ ("_id", s (string_of_int n)); ("n", i 100) ])));
  (* those who observe *)
  let seen = Hashtbl.create 1000 and told = ref [] and count_seen = ref 0 in
  let live = observe_changes log (Backend.query ()) ~added:(fun id _ -> Hashtbl.replace seen id ()) ~changed:(fun _ _ _ -> ()) ~removed:(Hashtbl.remove seen) in
  let counted = observe_changes counters (Backend.query ()) ~added:(fun _ _ -> ()) ~removed:ignore
      ~changed:(fun _ set _ -> Option.iter (fun n -> count_seen := n) (Bson.get_int set "n")) in
  let richest = Backend.query ~sort:(d [ ("n", i (-1)); ("_id", i 1) ]) ~limit:3 () and shown = ref [] in
  let list = subscribe accounts richest (fun docs -> shown := docs) in
  let each = watch log (function Inserted d -> told := d :: !told | Updated _ | Removed _ | Unknown -> fail "nothing but new documents") in
  (* those who work *)
  let over = ref false and logged = ref [] and increments = ref 0 and transfers = ref 0 and reads = ref 0 in
  let rec go f = if not !over then (f (); go f) in
  let write () = let id = insert log (d [ ("text", s "it goes on") ]) in logged := id :: !logged in
  let increment () = check_eq "it is there" ~expected:1 ~got:(update counters ~multi:false ~upsert:false (one "all") (more 1)); incr increments in
  let read () = check_eq "all accounts" ~expected:10 ~got:(count accounts (d [])); incr reads in
  let transfer () =
    let account () = one (string_of_int (Random.int 10)) in
    transaction (fun () ->
        let from = account () and into = account () in
        ignore (update accounts ~multi:false ~upsert:false from (more (-7)));
        ignore (update accounts ~multi:false ~upsert:false into (more 7));
        ignore (insert log (d [ ("text", s "a transfer") ])));
    incr transfers
  in
  let fail_one what f =
    let before = (List.length !logged, !increments, !transfers, !reads) and began = Unix.gettimeofday () in
    let old = Cluster.primary cluster in
    f old;
    ignore (Cluster.primary cluster ~other_than:[ old ]);
    let went_on (a, b, c, d) = List.length !logged > a + 5 && !increments > b + 5 && !transfers > c + 5 && !reads > d + 5 in
    settle (fun () -> went_on before);
    check (what ^ ": all go on") (went_on before);
    if Sys.getenv_opt "SHOW" <> None then
      Printf.printf "%s: %.1f s, %d logged, %d counted, %d transfers, %d reads\n%!" what (Unix.gettimeofday () -. began) (List.length !logged) !increments !transfers !reads;
    old
  in
  let trouble () =
    settle (fun () -> !transfers > 5);
    ignore (fail_one "it steps down" Cluster.step_down);
    let gone = fail_one "it is killed" Cluster.kill in
    Cluster.run gone;
    let frozen = fail_one "it hangs" Cluster.freeze in
    Cluster.thaw frozen;
    let before = !transfers in
    settle (fun () -> !transfers > before + 20);
    over := true
  in
  Eio.Fiber.all (trouble :: List.concat_map (fun f -> List.init 4 (fun _ () -> go f)) [ write; increment; read; transfer ]);
  (* and what there is now *)
  let there = find log (Backend.query ()) in
  check_eq "what was logged, once each" ~expected:(List.length !logged + !transfers) ~got:(List.length there);
  let there_ids = ids there in
  check "none of it is lost" (List.for_all (let t = Hashtbl.create 1000 in List.iter (fun id -> Hashtbl.replace t id ()) there_ids; Hashtbl.mem t) !logged);
  check_eq "increments" ~expected:!increments ~got:(number counters "all");
  check_eq "no money is lost or made" ~expected:1000 ~got:(List.fold_left (fun n d -> n + Option.get (Bson.get_int d "n")) 0 (find accounts (Backend.query ())));
  settle (fun () -> Hashtbl.length seen = List.length there && List.length !told >= List.length there && !count_seen = !increments);
  check_eq "the live query has them" ~expected:there_ids ~got:(List.sort String.compare (Hashtbl.fold (fun id () all -> id :: all) seen []));
  check_eq "each change was told once" ~expected:there_ids ~got:(ids !told);
  check_eq "and the last count" ~expected:!increments ~got:!count_seen;
  let now_richest = find accounts richest in
  settle (fun () -> !shown = now_richest);
  check_eq "a list is the one that there is" ~expected:now_richest ~got:!shown;
  List.iter (fun (h : Backend.handle) -> h.stop ()) [ live; counted; each; list ]
