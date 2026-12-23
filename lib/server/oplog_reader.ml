open Burrow

(* So many entries of a transaction are looked at together, those from 0 to 99, from 100 to 199 and so on. So a large one is never in
   memory as a whole, and it is divided in the same way from whichever end one comes. *)
let together = 100

type block = { db : string; entries : Oplog.entry list; of_ : int }
type t = { databases : Databases.t; more : pace:(unit -> unit) -> Bson.t list option; mutable ready : Bson.t list }

let time { entries; _ } = (List.hd entries).time
let documents { db; entries; of_ } = Oplog_entry.documents ~db ~of_ entries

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

let entries_of engine (e : Oplog.entry) =
  match Engine.oplog_at engine e.time with Some last -> last.lsn - e.lsn + e.index + 1 | None -> e.index + 1

let next_block ~pace logs =
  let rec rest (source : Logs.source) (last : Oplog.entry) entries =
    let block of_ = { db = source.db; entries = List.rev entries; of_ } in
    match Logs.peek ~pace logs with
    | Some (its, e) when its == source && e.time = last.time ->
      if e.index mod together = 0 then block (entries_of source.engine e) else begin ignore (Logs.next ~pace logs); rest source e (e :: entries) end
    | _ -> block (last.index + 1)
  in
  Option.map (fun (source, e) -> rest source e [ e ]) (Logs.next ~pace logs)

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

let rec blocks_before db engine lsn ~of_ () =
  let read ~after n = match Engine.oplog_read engine ~after n with Some (entries, _) -> entries | None -> [] in
  match if lsn = 0 then [] else read ~after:(lsn - 1) 1 with
  | [ last ] -> (
    let n = (last.index mod together) + 1 and of_ = Option.value ~default:(last.index + 1) of_ in
    match if n = 1 then [ last ] else read ~after:(lsn - n) n with
    | [] -> Seq.Nil
    | entries -> Cons ({ db; entries; of_ }, blocks_before db engine (lsn - n) ~of_:(if last.index < together then None else Some of_)))
  | _ -> Seq.Nil

let backwards databases ~since =
  let all = Databases.all databases in
  let since = from all since and settled = Logs.settled (Logs.read ~docs:1 (Logs.joined [] all (Logs.whole ~at:Engine.oplog_last))) in
  let blocks (db, engine) =
    let last = if settled = max_int then Some (Engine.oplog_last engine) else Engine.oplog_at engine settled in
    match last with Some { lsn; _ } -> blocks_before db engine lsn ~of_:None | None -> Seq.empty
  in
  let later a b = Int.compare (time b) (time a) in
  let left = ref (List.fold_left (fun merged database -> Seq.sorted_merge later merged (blocks database)) Seq.empty all) in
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
