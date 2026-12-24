(* What was done to the files of one database, or of several, and what a power failure may leave of it. *)

type what = Written | Order_begun | Order_done | Sync_begun | Sync_done | Names_done | Removed | Safe (* somebody was told that this change is *)
type file = Data | New (* what will be the data file, under another name *) | Sync | Decision (* of a commit of several *)

type event = {
  what : what;
  file : file;
  name : string; (* from the watched directory on *)
  at : int; (* where, or the number of the event with which this one has begun *)
  data : string;
}

external run : string -> unit = "power_run"
(** the name of the time since the system was started *)

external slow : int -> unit = "power_slow"
(** so many microseconds the disk takes at most *)

external watch : string -> unit = "power_watch"
(** only the files in this directory, and those of the databases that lie in it *)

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

external kill_after : int -> unit = "power_kill_after"
(** whoever does the event that is so many behind the last one, right then; nobody if it is 0 *)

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

let sector = 512
let pick l = List.nth l (Random.int (List.length l))

(* The disk writes by the sector. While it has not been told to be done, it may have any of the states that a sector was in
   since: all that was written to it up to some moment. When it is told to keep the order, nothing that comes later is
   there before all that came earlier. If it is at work at that moment, a sector may be torn. [`Worst]: only what is certain
   is there. [`Gone]: the same without the files that were removed. [`Best]: everything is.

   The files are known by their names, and what comes back are those that are there. *)
let left_of how (before : (string * string) list) (events : event array) =
  let pick l = match how with `Any -> pick l | `Worst | `Gone -> List.hd l | `Best -> List.nth l (List.length l - 1) in
  let n = Array.length events in
  let name e = if e.file = New then String.sub e.name 0 (String.length e.name - String.length "new.mdb") ^ "data.mdb" else e.name in
  (* where something begins and where it is done *)
  let spans done_ = List.filter_map (fun k -> let e = events.(k) in if e.what = done_ then Some (name e, e.at, k) else None) (List.init n Fun.id) in
  let orders = spans Order_done and syncs = spans Sync_done in
  let told = List.fold_left (fun m (_, from, _) -> max m from) (-1) syncs in
  let sure, open_ = List.partition (fun (_, _, over) -> over < told) orders in
  let some = pick [ 0; Random.int (List.length open_ + 1); List.length open_ ] in
  let kept = sure @ List.filteri (fun k _ -> k < some) open_ and not_kept = List.filteri (fun k _ -> k >= some) open_ in
  let most = match not_kept with (_, _, over) :: _ -> over | [] -> n in
  let least which = List.fold_left (fun m (file, from, _) -> if file = which then max m from else m) 0 (kept @ syncs) in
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
  let touches what which e = e.what = what && name e = which in
  (* The names of a directory are certain when they were synced and something else was after that. A new data file has another one until it is whole. *)
  let has_name which =
    let of_its_directory e = e.what = Names_done && Filename.dirname e.name = Filename.dirname which in
    let is_certain from = Array.exists Fun.id (Array.mapi (fun k e -> k > from && k < told && of_its_directory e) events) in
    match (Array.find_index (touches Removed which) events, Array.find_index (touches Written which) events) with
    | Some gone, _ -> (not (is_certain gone)) && how <> `Gone && pick [ true; false ]
    | None, since ->
      List.mem_assoc which before || Option.fold ~none:false ~some:is_certain since || (Array.exists (fun e -> e.name = which) events && pick [ false; true ])
  in
  let file which =
    let least = least which and before = List.assoc_opt which before in
    let writes = List.filter (fun k -> touches Written which events.(k) && k < most) (List.init n Fun.id) in
    if not (has_name which) then None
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
      Some (which, Bytes.unsafe_to_string b)
    end
  in
  let written = List.filter_map (fun e -> if e.what = Written then Some (name e) else None) (Array.to_list events) in
  List.filter_map file (List.sort_uniq String.compare (List.map fst before @ written))

let read_file path = if Sys.file_exists path then Some (In_channel.with_open_bin path In_channel.input_all) else None

(* those of a database, or of all that lie in this directory *)
let rec names dir =
  let one name = if Sys.is_directory (Filename.concat dir name) then List.map (Filename.concat name) (names (Filename.concat dir name)) else [ name ] in
  List.concat_map one (List.sort String.compare (Array.to_list (Sys.readdir dir)))

let read_all dir = List.map (fun name -> (name, Option.get (read_file (Filename.concat dir name)))) (names dir)

(* over what is there, which is much faster than anew *)
let write_all dir files =
  let file (name, s) =
    let path = Filename.concat dir name in
    if not (Sys.file_exists (Filename.dirname path)) then Unix.mkdir (Filename.dirname path) 0o700;
    let file = Unix.openfile path [ O_WRONLY; O_CREAT ] 0o600 in
    Fun.protect ~finally:(fun () -> Unix.close file) (fun () ->
        ignore (Unix.write_substring file s 0 (String.length s));
        Unix.ftruncate file (String.length s))
  in
  List.iter (fun name -> if not (List.mem_assoc name files) then Sys.remove (Filename.concat dir name)) (names dir);
  List.iter file files

(* The first part of sync.mdb is memory that is shared, and nobody knows when it is written. *)
let with_memory_of dir files =
  let one (name, content) =
    match if Filename.basename name = "sync.mdb" then read_file (Filename.concat dir name) else None with
    | Some live when String.length content >= 16384 && String.length live >= 16384 ->
      (name, String.sub live 0 16384 ^ String.sub content 16384 (String.length content - 16384))
    | _ -> (name, content)
  in
  List.map one files
