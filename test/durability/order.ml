(* Whether nothing can come to the disk before what it needs there. Files that are made at random show what one power failure leaves if the disk writes in one
   order. This looks at what was done, and so at every order: a write is on the disk before all that comes after the disk was told to have it first. *)

open Recorder

let u16 = String.get_uint16_le
let u64 s at = Int64.to_int (String.get_int64_le s at)

(* ---- what comes before what ------------------------------------------------------------------------------------------------- *)

let from_the_start = -1
let never = max_int

(* For each event the number of another one: whatever comes behind that one gets to the disk later. *)
let certain_after (events : event array) =
  let n = Array.length events in
  let all = List.init n Fun.id in
  let is_done k = match events.(k).what with Order_done | Sync_done -> true | _ -> false in
  (* for each place in the record the first of these that has begun behind it *)
  let first_of begun ks =
    let found = Array.make (n + 1) never in
    List.iter (fun k -> found.(begun k) <- min k found.(begun k)) ks;
    for k = n - 1 downto 0 do found.(k) <- min found.(k) found.(k + 1) done;
    found
  in
  let of_each_file is begun =
    let known = Hashtbl.create 8 in
    let make name = let it = first_of begun (List.filter (fun k -> is k && events.(k).name = name) all) in Hashtbl.replace known name it; it in
    fun name -> match Hashtbl.find_opt known name with Some it -> it | None -> make name
  in
  let begun k = events.(k).at in
  let of_any = first_of begun (List.filter is_done all) in
  let of_file = of_each_file is_done begun and sent = of_each_file (fun k -> events.(k).what = Sent) Fun.id in
  let one k (e : event) =
    match e.what with
    | Written -> let sent = (sent e.name).(k) in min (of_file e.name).(k) (if sent = never then never else of_any.(sent))
    | Names_done -> of_any.(k)
    | _ -> never
  in
  Array.mapi one events

(* ---- what is written -------------------------------------------------------------------------------------------------------- *)

let page = 4096

(* What a meta page leads to, but for the pages that are free. *)
let pages_of file meta =
  let seen = Hashtbl.create 64 in
  let rec tree s at = let root = u64 s (at + 40) in if root >= 0 then walk root
  and walk number =
    Hashtbl.replace seen number ();
    let at = number * page in
    let nodes = List.init (u16 file (at + 20) / 2) (fun k -> at + 24 + u16 file (at + 24 + (2 * k))) in
    if u16 file (at + 18) land 1 = 1 then List.iter (fun at -> walk (u16 file at lor (u16 file (at + 2) lsl 16) lor (u16 file (at + 4) lsl 32))) nodes
    else List.iter leaf nodes
  and leaf at =
    let flags = u16 file (at + 4) and data = at + 8 + ((u16 file (at + 6) + 1) land lnot 1) in
    if flags land 1 = 1 then for k = 0 to u64 file (data + 16) - 1 do Hashtbl.replace seen (u64 file data + k) () done;
    if flags land 2 = 2 then tree file data
  in
  tree meta 24;
  tree meta 72;
  seen

(* Both a note and a record have a state behind their first number, as it is in env.h. *)
type state = { id : int; pages : (int, unit) Hashtbl.t }
type note = { state : state; which : int; commit : string; place : int; noted : int }
type record = { of_ : state option; at : int; recorded : int }
type decision = { dir : string; decided : int; named : int }

let kind s = if String.length s < 176 then 0L else String.get_int64_le s 0
let is_note s = kind s = 0x3165746f4e4b5242L
let is_record s = kind s = 0x31636e79534b5242L
let state_in s ~file = { id = u64 s 8; pages = pages_of file (String.sub s 32 136) }
let commit_in note = Filename.basename (String.sub note 184 (String.index_from note 184 '\000' - 184))

(* as burrow_sum *)
let sum s = String.fold_left (fun sum c -> Int64.mul (Int64.logxor sum (Int64.of_int (Char.code c))) 0x100000001b3L) 0xcbf29ce484222325L s

(* A power failure may leave a part of a decision, or another one in its place. *)
let is_decision name s =
  String.length s >= 32
  && String.get_int64_le s 0 = 0x316c6c41734b5242L
  && String.get_int64_le s 16 = sum ("/" ^ name)
  && String.get_int64_le s 24 = sum (String.sub s 0 24)
let places_of_notes = [ 1024; 1024 + 1008; 1024 + (2 * 1008) ]
let places_of_records = [ 16384; 32768 ]

(* ---- what the disk may have ------------------------------------------------------------------------------------------------- *)

(* a database, by the name of its directory *)
type database = {
  mutable file : Bytes.t;
  written : (int, int) Hashtbl.t; (* when each page was the last time *)
  mutable notes : note list; (* one for each place *)
  mutable records : record list; (* the last one first *)
}

type t = {
  is_before : int -> int -> bool; (* whether what was done at the first is on the disk if what was done at the second is *)
  refuse : 'a. int -> string -> 'a;
  databases : (string, database) Hashtbl.t;
  decisions : (string, decision) Hashtbl.t;
}

let refuse t k format = Printf.ksprintf (t.refuse k) format

let database t name =
  match Hashtbl.find_opt t.databases name with
  | Some db -> db
  | None -> let db = { file = Bytes.empty; written = Hashtbl.create 64; notes = []; records = [] } in Hashtbl.replace t.databases name db; db

let write db at data =
  let over = at + String.length data and had = Bytes.length db.file in
  if had < over then db.file <- Bytes.cat db.file (Bytes.make (over + (64 * page) - had) '\000');
  Bytes.blit_string data 0 db.file at (String.length data)

(* If what was done at [k] is on the disk, a place has the last record that was certain by then, or a later one, or nothing whole. *)
let may_have t db k place =
  let rec go = function
    | [] -> [ None ]
    | r :: _ when t.is_before r.recorded k -> [ Option.map (fun state -> (state, r.recorded)) r.of_ ]
    | r :: before -> Option.map (fun state -> (state, r.recorded)) r.of_ :: None :: go before
  in
  go (List.filter (fun r -> r.at = place) db.records)

(* the state that the database would come back to, and when it was recorded: the later one of both places *)
let may_come_back t db k =
  let later a b = match (a, b) with Some ((a : state), _), Some ((b : state), _) when a.id < b.id -> true | None, Some _ -> true | _ -> false in
  let of_ = List.map (may_have t db k) places_of_records in
  List.fold_left (fun found l -> List.concat_map (fun a -> List.map (fun b -> if later a b then b else a) l) found) [ None ] of_

let is_decided t note k =
  match Hashtbl.find_opt t.decisions note.commit with Some d -> d.named <> never && t.is_before d.decided k && t.is_before d.named k | None -> false

(* This database would have that commit without this note, by a record or because a later commit is there. *)
let has_without t db note k =
  List.for_all (function Some ((state : state), _) -> state.id >= note.state.id | None -> false) (may_come_back t db k)
  || List.exists (fun later -> later.state.id > note.state.id && t.is_before later.noted k && is_decided t later k) db.notes

(* ---- the rules --------------------------------------------------------------------------------------------------------------- *)

let needs_no_note t k what (name, db, note) =
  if Hashtbl.mem t.decisions note.commit && not (has_without t db note k) then refuse t k "%s, and %s does not have %s without it" what name note.commit

let part_of t commit =
  Hashtbl.fold (fun name db found -> List.filter_map (fun note -> if note.commit = commit then Some (name, db, note) else None) db.notes @ found) t.databases []

(* all pages of a state are on the disk *)
let needs_pages t k name db (state : state) what =
  let is_there number = match Hashtbl.find_opt db.written number with Some at -> t.is_before at k | None -> true in
  Hashtbl.iter (fun number () -> if not (is_there number) then refuse t k "%s, and %s may not have page %d of state %d" what name number state.id) state.pages

let into_page t name db k number =
  let has (state : state) = Hashtbl.mem state.pages number in
  let is_kept = function
    | Some (state, _) when has state -> refuse t k "page %d is written over, and %s may come back to state %d" number name state.id
    | _ -> ()
  in
  List.iter is_kept (may_come_back t db k);
  List.iter (fun note -> if has note.state then needs_no_note t k (Printf.sprintf "page %d is written over" number) (name, db, note)) db.notes

let into_data t name db k at data =
  for number = at / page to (at + String.length data - 1) / page do
    if number >= 2 then into_page t name db k number;
    Hashtbl.replace db.written number k
  done;
  if at < 2 * page && is_note data then begin
    let there, others = List.partition (fun note -> note.place = at) db.notes in
    List.iter (fun note -> needs_no_note t k "another note takes its place" (name, db, note)) there;
    let state = state_in data ~file:(Bytes.unsafe_to_string db.file) in
    db.notes <- { state; which = u64 data 168; commit = commit_in data; place = at; noted = k } :: others
  end

let into_sync t name db k at data =
  let of_ = if is_record data then Some (state_in data ~file:(Bytes.unsafe_to_string db.file)) else None in
  let had_one = List.for_all Option.is_some (may_come_back t db k) in
  let is_told (state : state) note = (not (Hashtbl.mem t.decisions note.commit)) || note.state.id > state.id || is_decided t note k in
  let one (state : state) =
    needs_pages t k name db state "it is recorded";
    List.iter (fun note -> if not (is_told state note) then refuse t k "%s has %s for sure, and the others may not" name note.commit) db.notes
  in
  let is_there number at = if not (t.is_before at k) then refuse t k "%s goes on without a record, and may not have page %d" name number in
  (match of_ with Some state -> one state | None -> Hashtbl.iter is_there db.written);
  db.records <- { of_; at; recorded = k } :: db.records;
  let written number = Option.value ~default:from_the_start (Hashtbl.find_opt db.written number) in
  let is_whole ((state : state), recorded) = Hashtbl.fold (fun number () yes -> yes && written number <= recorded) state.pages true in
  let one = function
    | None -> if had_one && of_ <> None then refuse t k "%s may have no record any more" name
    | Some (state, recorded) -> if not (is_whole (state, recorded)) then refuse t k "%s may come back to state %d, which is gone" name state.id
  in
  List.iter one (may_come_back t db k)

let into_decision t dir commit k at =
  let part = part_of t commit in
  if at > 0 then List.iter (needs_no_note t k "this is a mark") (List.filter (fun (_, _, note) -> 32 + (8 * note.which) = at) part)
  else begin
    let one (name, db, note) =
      if not (t.is_before note.noted k) then refuse t k "it is decided, and %s may not know what" name;
      needs_pages t k name db note.state "it is decided"
    in
    List.iter one part;
    Hashtbl.replace t.decisions commit { dir; decided = k; named = never }
  end

let step t k (e : event) =
  let name = Filename.dirname e.name and last = Filename.basename e.name in
  match (e.what, e.file) with
  | Written, Data -> let db = database t name in into_data t name db k e.at e.data; write db e.at e.data
  | Written, New -> if e.at = 0 then Hashtbl.remove t.databases name; write (database t name) e.at e.data
  | Written, Sync -> into_sync t name (database t name) k e.at e.data
  | Written, Decision -> into_decision t name last k e.at
  | Names_done, _ -> Hashtbl.filter_map_inplace (fun _ d -> Some (if d.dir = name && d.named = never then { d with named = k } else d)) t.decisions
  | Removed, Decision -> List.iter (needs_no_note t k "the decision goes") (part_of t last)
  | _ -> ()

(* What the disk has at first. Of an older record only the number counts, for its pages may have been used again. *)
let begin_with t before =
  let part s at = if String.length s >= at + 1008 then String.sub s at 1008 else "" in
  let each f = List.iter (fun (name, s) -> f (Filename.dirname name) (Filename.basename name) s) before in
  let records db s =
    let all = List.filter_map (fun at -> let r = part s at in if is_record r then Some (at, r) else None) places_of_records in
    let last = List.fold_left (fun last (_, r) -> max last (u64 r 8)) 0 all in
    let one (at, r) =
      let id = u64 r 8 in
      { of_ = Some (if id = last then state_in r ~file:(Bytes.unsafe_to_string db.file) else { id; pages = Hashtbl.create 1 }); at; recorded = from_the_start }
    in
    db.records <- List.map one all;
    last
  in
  let notes db s ~saved =
    let one at =
      let n = part s at in
      if not (is_note n && u64 n 8 > saved && Hashtbl.mem t.decisions (commit_in n)) then None
      else Some { state = state_in n ~file:(Bytes.unsafe_to_string db.file); which = u64 n 168; commit = commit_in n; place = at; noted = from_the_start }
    in
    db.notes <- List.filter_map one places_of_notes
  in
  let was_decided dir name = Hashtbl.replace t.decisions name { dir; decided = from_the_start; named = from_the_start } in
  each (fun dir name s -> if kind_of name = "commit" && is_decision name s then was_decided dir name);
  each (fun dir name s -> if name = "data.mdb" then write (database t dir) 0 s);
  each (fun dir name s -> if name = "sync.mdb" then let db = database t dir in notes db (Bytes.to_string db.file) ~saved:(records db s))

(* [before]: the files that the disk has at first
   @raise Failure if there is an order in which a power failure would part the databases of a commit, or leave one of them without its pages *)
let check before (events : event array) =
  let certain = certain_after events in
  let refuse k why = explained_by (Array.sub events 0 (k + 1)) (fun () -> failwith (Printf.sprintf "%d may come to the disk too early: %s" k why)) in
  let t = { is_before = (fun j k -> j = from_the_start || certain.(j) < k); refuse; databases = Hashtbl.create 8; decisions = Hashtbl.create 8 } in
  begin_with t before;
  Array.iteri (step t) events
