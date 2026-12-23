(* The same work on Burrow and on a mongod, and what it takes: for large.ml and places.ml. *)

module Engine = Burrow.Engine
module Client = Burrow_mongoc.Client

type side = { db : Burrow_db.t; insert : string -> Bson.t list -> unit; size : unit -> float }

let clock f = let start = Unix.gettimeofday () in f (); (Unix.gettimeofday () -. start) *. 1000.

(* the least of several runs in milliseconds, and the largest heap in MB that was seen at the end of a collection *)
let measured ~runs f =
  Gc.full_major ();
  let words = ref 0 in
  let look () = words := max !words (Gc.quick_stat ()).heap_words in
  let alarm = Gc.create_alarm look in
  let best = List.fold_left Float.min infinity (List.init runs f) in
  Gc.delete_alarm alarm;
  look ();
  (best, float !words *. 8. /. 1e6)

let load side (name, make, many) =
  let batch n = let docs = List.init 1000 (fun k -> make ((n * 1000) + k)) in clock (fun () -> side.insert name docs) in
  let batches = many / 1000 in
  ("load 1000 " ^ name, measured ~runs:1 (fun _ -> List.fold_left ( +. ) 0. (List.init batches batch) /. float batches))

let index side (c, name, keys, unique) =
  let build () = Burrow_db.ensure_index (Burrow_db.collection side.db c) ~name ~keys:(Bson.doc keys) ~unique ~sparse:false in
  ("index " ^ c ^ "." ^ name, measured ~runs:1 (fun _ -> clock build))

(* [f] is asked so many times in each run, with another number each time *)
let ask side ~runs (name, times, f) =
  (* a write happens only once *)
  if runs > 1 then f side.db 0;
  prerr_endline (Printf.sprintf "%s: %.3f ms" name (clock (fun () -> f side.db 1)));
  let run r = clock (fun () -> for n = 1 to times do f side.db ((r * times) + n) done) /. float times in
  (name, measured ~runs run)

let burrow measure =
  let dir = Filename.temp_dir "burrow-bench" "" in
  Fun.protect ~finally:(fun () -> ignore (Sys.command (Filename.quote_command "rm" [ "-r"; dir ]))) @@ fun () ->
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let engine = Engine.open_ ~sw ~durability:Burrow.Store.No_sync dir in
  measure
    { db = Burrow_db.embedded engine;
      insert = (fun name docs -> ignore (Engine.insert_many engine (Engine.collection engine name) docs));
      size = (fun () -> Int64.to_float (Engine.usage engine).used_bytes) }

let mongod ~name address measure =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let run = Client.run (Client.connect ~sw address) ~db:name in
  ignore (run [ ("dropDatabase", Bson.int 1) ]);
  let found = measure
    { db = Burrow_db.connect ~sw address;
      insert = (fun name docs -> ignore (run [ ("insert", Bson.str name); ("documents", Bson.array docs) ]));
      size = (fun () -> Option.value ~default:0. (Bson.get_float (run [ ("dbStats", Bson.int 1) ]) "totalSize")) }
  in
  ignore (run [ ("dropDatabase", Bson.int 1) ]);
  found

(* What [measure] says of both: the times, and the size on disk. The mongod is the one at the address, or one of its own if one is
   installed. *)
let table ~name ~title ?address measure =
  Burrow_mongoc.install ();
  let ours, our_size = burrow measure in
  let theirs =
    match address with
    | Some address -> Some (mongod ~name (address ^ "/" ^ name ^ "?directConnection=true") measure)
    | None -> Option.map (fun _ -> Burrow_mongoc.Mongod.(with_ (fun server -> mongod ~name (uri ~db:name server) measure))) (Burrow_mongoc.Mongod.find ())
  in
  let shown ms = Printf.sprintf (if ms < 1. then "%.4f" else if ms < 100. then "%.2f" else "%.0f") ms in
  Printf.printf "%s, milliseconds for one\n\n%-38s%12s%12s%12s%12s\n" title "" "Burrow" "heap, MB" "mongod" "times";
  let row name ms heap theirs =
    Printf.printf "%-38s%12s%12s" name (shown ms) heap;
    Option.iter (fun theirs -> Printf.printf "%12s%12.1f" (shown theirs) (theirs /. ms)) theirs;
    print_newline ()
  in
  List.iteri (fun n (name, (ms, heap)) -> row name ms (Printf.sprintf "%.0f" heap) (Option.map (fun (rows, _) -> fst (snd (List.nth rows n))) theirs)) ours;
  row "on disk, with the indexes, MB" (our_size /. 1e6) "" (Option.map (fun (_, size) -> size /. 1e6) theirs)
