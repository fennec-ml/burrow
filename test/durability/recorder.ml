(* What was done to the files of one database, and what a power failure may leave of it. *)

type what = Written | Order_begun | Order_done | Sync_begun | Sync_done | Names_done | Safe (* somebody was told that this change is *)
type file = Data | New (* what will be the data file, under another name *) | Sync
type event = { what : what; file : file; at : int; (* where, or which process *) data : string }

external run : string -> unit = "power_run"
(** the name of the time since the system was started *)

external slow : int -> unit = "power_slow"
(** so many microseconds the disk takes at most *)

external watch : string -> unit = "power_watch"
(** only the files in this directory *)

external stop : unit -> unit = "power_stop"
(** Nothing is written until [go_on], and none of the processes is between a write and the note of it. *)

external go_on : unit -> unit = "power_go_on"
let at_rest f = stop (); Fun.protect ~finally:go_on f

external saving : unit -> bool = "power_saving"
(** a record was written and is not on the disk yet *)

external position : unit -> int = "power_position"
external events : unit -> event array = "power_events"

external forget : unit -> unit = "power_forget"
(** Begins the record, and has to come first. Processes that are forked afterwards write into the same one. *)

external kill : what -> file -> unit = "power_kill"
(** the next process that has done this, right then *)

external killed : unit -> bool = "power_killed"
external safe : int -> unit = "power_safe"

external broken : bool -> unit = "power_broken"
(** from now on, nothing comes to the disk any more, and it says so *)

type reading =
  | Quick
  | Busy (* everything is in memory, but there is always somebody else who has to be waited for *)
  | Far (* nothing is that was not asked for *)

external reading : reading -> unit = "power_reading"
(** Of one thread. Quick at first. *)

external asked : unit -> (int * int) array = "power_asked"
(** what the disk was asked for since then, by its place and size in the file *)

external looks : unit -> int = "power_looks"
(** at whether something is in memory *)

type files = { data : string option; sync : string option }

let sector = 512
let pick l = List.nth l (Random.int (List.length l))

(* The disk writes by the sector. While it has not been told to be done, it may have any of the states that a sector was in
   since: all that was written to it up to some moment. When it is told to keep the order, nothing that comes later is
   there before all that came earlier. If it is at work at that moment, a sector may be torn. [`Worst]: only what is certain
   is there. [`Best]: everything is. *)
let after_power_failure how (before : files) (events : event array) : files =
  let pick l = match how with `Any -> pick l | `Worst -> List.hd l | `Best -> List.nth l (List.length l - 1) in
  let n = Array.length events in
  (* where something begins and where it is done; a process never does more than one at a time *)
  let spans begun done_ =
    let from = Hashtbl.create 8 and all = ref [] in
    Array.iteri (fun k e -> if e.what = begun then Hashtbl.replace from e.at k else if e.what = done_ then all := (e.file, Hashtbl.find from e.at, k) :: !all) events;
    List.rev !all
  in
  let orders = spans Order_begun Order_done and syncs = spans Sync_begun Sync_done in
  let told = List.fold_left (fun m (_, from, _) -> max m from) (-1) syncs in
  let sure, open_ = List.partition (fun (_, _, over) -> over < told) orders in
  let some = pick [ 0; Random.int (List.length open_ + 1); List.length open_ ] in
  let kept = sure @ List.filteri (fun k _ -> k < some) open_ and not_kept = List.filteri (fun k _ -> k >= some) open_ in
  let most = match not_kept with (_, _, over) :: _ -> over | [] -> n in
  let one_of which file = file = which || (which = Data && file = New) in
  let least which = List.fold_left (fun m (file, from, _) -> if one_of which file then max m from else m) 0 (kept @ syncs) in
  let remembered f = let known = Hashtbl.create 64 in fun k -> match Hashtbl.find_opt known k with Some u -> u | None -> let u = f k in Hashtbl.replace known k u; u in
  let share = Random.int 101 in
  let some least _ = if Random.int 100 < share then most else least in
  (* up to where a sector has what was written to it *)
  let until least =
    match pick [ `None; `Sectors; `Pages; `Moments; `First; `All ] with
    | `None -> fun _ -> least
    | `All -> fun _ -> most
    | `Sectors -> remembered (some least)
    | `Pages -> let page = remembered (some least) in fun k -> page (k / 8)
    | `Moments -> remembered (fun _ -> least + Random.int (most - least + 1))
    (* the first pages are the ones that lead to the others *)
    | `First -> fun k -> if k < 16 then most else least
  in
  let file which before =
    let least = least which in
    let writes = List.filter (fun k -> events.(k).what = Written && one_of which events.(k).file && k < most) (List.init n Fun.id) in
    let happened f = Array.exists f events in
    let has_name = happened (fun e -> e.what = Names_done) || (happened (fun e -> e.file = which) && pick [ false; true ]) in
    if before = None && not has_name then None
    else begin
      let start = Option.value ~default:"" before in
      let ends below = List.fold_left (fun m k -> if k < below then max m (events.(k).at + String.length events.(k).data) else m) (String.length start) writes in
      let short = ends least and long = ends most in
      let size = pick [ short; short + (Random.int (((long - short) / sector) + 1) * sector); long; long ] in
      let b = Bytes.make size (pick [ '\000'; '\255' ]) in
      Bytes.blit_string start 0 b 0 (min size (String.length start));
      let until = until least in
      let torn = remembered (fun _ -> how = `Any && Random.int 10 = 0) in
      List.iter
        (fun k ->
          let { at; data; _ } = events.(k) in
          let rec go from =
            if from < String.length data then begin
              let place = at + from in
              let here = min (String.length data - from) (sector - (place mod sector)) in
              let some = if k >= least && torn (place / sector) then Random.int (here + 1) else here in
              if (k < least || k < until (place / sector)) && place < size then Bytes.blit_string data from b place (min some (size - place));
              go (from + here)
            end
          in
          go 0)
        writes;
      Some (Bytes.unsafe_to_string b)
    end
  in
  { data = file Data before.data; sync = file Sync before.sync }

let read_file path = if Sys.file_exists path then Some (In_channel.with_open_bin path In_channel.input_all) else None

(* The first part of sync.mdb is memory that is shared, and nobody knows when it is written. *)
let with_memory_of dir files =
  match (files.sync, read_file (Filename.concat dir "sync.mdb")) with
  | Some sync, Some live when String.length sync >= 16384 && String.length live >= 16384 -> { files with sync = Some (String.sub live 0 16384 ^ String.sub sync 16384 (String.length sync - 16384)) }
  | _ -> files

let read dir = { data = read_file (Filename.concat dir "data.mdb"); sync = read_file (Filename.concat dir "sync.mdb") }

(* over what is there, which is much faster than anew *)
let write dir files =
  let file name content =
    let path = Filename.concat dir name in
    match content with
    | None -> if Sys.file_exists path then Sys.remove path
    | Some s ->
      let file = Unix.openfile path [ O_WRONLY; O_CREAT ] 0o600 in
      Fun.protect ~finally:(fun () -> Unix.close file) (fun () ->
          ignore (Unix.write_substring file s 0 (String.length s));
          Unix.ftruncate file (String.length s))
  in
  file "data.mdb" files.data;
  file "sync.mdb" files.sync
