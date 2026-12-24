open Burrow

(* So many entries of a transaction are looked at together, those from 0 to 99, from 100 to 199 and so on. So a large one is never in
   memory as a whole, and it is divided in the same way from whichever end one comes. They can be of several databases. *)
let together = 100

type block = { entries : (string * Oplog.entry) list; of_ : int }
type t = { databases : Databases.t; more : pace:(unit -> unit) -> Bson.t list option; mutable ready : Bson.t list }

let first { entries; _ } = snd (List.hd entries)
let time block = (first block).time
let begins_one e = Oplog.nth e mod together = 0
let documents { entries; of_ } = Oplog_entry.documents ~of_ entries

(* in its transaction *)
let is_next (last : Oplog.entry) (e : Oplog.entry) = e.time = last.time && Oplog.nth e = Oplog.nth last + 1

(* ---- how far back ------------------------------------------------------------------------------------------ *)

(* The time from which on all that was written is there. *)
let rec oldest engine =
  match Engine.oplog_at engine Clock.none with
  | Some _ -> Clock.none
  | None -> (
    match Engine.oplog_read engine ~after:(Engine.oplog_first engine - 1) 1 with
    | Some (e :: _, _) -> e.time
    | Some ([], begun) -> begun.time + 1
    | None -> oldest engine)

let from databases since = List.fold_left (fun time (_, engine) -> max time (oldest engine)) since databases

let before time engine : Oplog.place =
  match Engine.oplog_at engine (max Clock.none (time - 1)) with Some place -> place | None -> { lsn = Engine.oplog_first engine - 1; time }

(* ---- forwards ------------------------------------------------------------------------------------------------ *)

(* how many its transaction has, if the log ends with this one or as it is *)
let all_of ?engine (e : Oplog.entry) =
  match (e.share, Option.bind engine (fun engine -> Engine.oplog_at engine e.time)) with
  | Some { all; _ }, _ -> all
  | None, Some last -> last.lsn - e.lsn + e.index + 1
  | None, None -> e.index + 1

let next_block ~pace logs =
  let rec rest last entries =
    match Logs.peek ~pace logs with
    | Some (source, e) when is_next last e ->
      if begins_one e then { entries = List.rev entries; of_ = all_of ~engine:source.engine e }
      else begin ignore (Logs.next ~pace logs); rest e ((source.db, e) :: entries) end
    | _ -> { entries = List.rev entries; of_ = all_of last }
  in
  Option.map (fun ((source : Logs.source), e) -> rest e [ (source.db, e) ]) (Logs.next ~pace logs)

let forwards databases ~since =
  let told = ref (from (Databases.all databases) since) and sources = ref [] and logs = ref None in
  let look () =
    let now = Clock.now () in
    sources := Logs.joined !sources (Databases.all databases) (Logs.whole ~at:(before !told));
    Logs.read ~now ~docs:together !sources
  in
  fun ~pace ->
    let there = match !logs with Some there -> there | None -> look () in
    let block = next_block ~pace there in
    (* what is written later is seen by who looks again *)
    logs := Option.map (fun _ -> there) block;
    Option.iter (fun block -> told := time block) block;
    Option.map documents block

(* ---- backwards -------------------------------------------------------------------------------------------------- *)

(* what one database has of each *)
let rec blocks_before db engine lsn ~of_ () =
  let read ~after n = match Engine.oplog_read engine ~after n with Some (entries, _) -> entries | None -> [] in
  match if lsn = 0 then [] else read ~after:(lsn - 1) 1 with
  | [ last ] -> (
    let n = min (last.index + 1) ((Oplog.nth last mod together) + 1) and of_ = Option.value ~default:(all_of last) of_ in
    match if n = 1 then [ last ] else read ~after:(lsn - n) n with
    | [] -> Seq.Nil
    | entries ->
      let block = { entries = List.map (fun e -> (db, e)) entries; of_ } in
      Cons (block, blocks_before db engine (lsn - n) ~of_:(if n = last.index + 1 then None else Some of_)))
  | _ -> Seq.Nil

let rec joined blocks () : _ Seq.node =
  match blocks () with
  | Seq.Nil -> Nil
  | Cons (block, rest) when begins_one (first block) -> Cons (block, joined rest)
  | Cons (block, rest) -> (
    match rest () with
    | Seq.Cons (before, rest) when is_next (snd (List.hd (List.rev before.entries))) (first block) ->
      joined (Seq.cons { block with entries = before.entries @ block.entries } rest) ()
    | rest -> Cons (block, joined (Fun.const rest)))

let backwards databases ~since =
  let all = Databases.all databases in
  let since = from all since and newest = List.fold_left (fun time (_, engine) -> max time (Engine.oplog_last engine).time) Clock.none all in
  let blocks (db, engine) =
    match Engine.oplog_at engine newest with Some { lsn; _ } -> blocks_before db engine lsn ~of_:None | None -> Seq.empty
  in
  (* of those with the same time that of the last database comes first *)
  let later a b = Int.compare (time b) (time a) in
  let left = ref (joined (List.fold_left (fun merged database -> Seq.sorted_merge later (blocks database) merged) Seq.empty all)) in
  fun ~pace ->
    pace ();
    match !left () with
    | Cons (block, rest) when time block >= since -> left := rest; Some (List.rev (documents block))
    | _ -> None

(* ---- either way ---------------------------------------------------------------------------------------------------- *)

let open_ databases ~since ~backwards:back = { databases; more = (if back then backwards else forwards) databases ~since; ready = [] }

let rec next ?(pace = ignore) t =
  match t.ready with
  | entry :: rest -> t.ready <- rest; Some entry
  | [] -> ( match t.more ~pace with Some entries -> t.ready <- entries; next ~pace t | None -> None)

let await t ~seconds look = Databases.await t.databases ~seconds look

(* ---- what is asked of it --------------------------------------------------------------------------------------------- *)

let since selector =
  let greatest = (1 lsl 30) - 1 in
  let time = function Some (Bson.Timestamp { t; i }) -> Some (Clock.make t (min i greatest)) | _ -> None in
  let asked = Bson.get selector "ts" in
  let bound name = time (Option.bind asked (fun conditions -> Bson.get conditions name)) in
  match (time asked, bound "$gte", bound "$gt") with Some time, _, _ | None, Some time, _ -> time | None, None, Some time -> time + 1 | None, None, None -> Clock.none

let size databases =
  let add (sum : Engine.sizes) (_, engine) =
    let own = Engine.oplog_sizes engine in
    { sum with documents = sum.documents + own.documents; weight = sum.weight + own.weight; bytes = sum.bytes + own.bytes }
  in
  List.fold_left add { documents = 0; weight = 0; exact = true; bytes = 0; index_bytes = [] } (Databases.all databases)
