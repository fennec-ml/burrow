(* What was done to the files of one database, or of several, and what a power failure may leave of it. *)

type what =
  | Written
  | Order_begun
  | Order_done
  | Sync_begun
  | Sync_done
  | Sent
  | Failed (* one of these that began at [at], or a file could not be made *)
  | Names_done
  | Removed
  | Safe (* somebody was told that this change is *)

type file = Data | New (* what will be the data file, under another name *) | Sync | Decision (* of a commit of several *)

type event = {
  what : what;
  file : file;
  name : string; (* from the watched directory on *)
  at : int; (* where, or the number of the event with which this one has begun *)
  data : string;
  by : int; (* which process *)
}

external run : string -> unit = "power_run"
(** the name of the time since the system was started *)

external slow : int -> unit = "power_slow"
(** so many microseconds the disk takes at most *)

external meanwhile : Unix.file_descr -> Unix.file_descr -> unit = "power_meanwhile"
(** The next time that this process waits for the disk it writes a byte to the first one, and reads one from the second one before that comes to an end. *)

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
external number : int -> unit = "power_number"
(** this process is the first or the second of two that take turns *)

external take_turns : int -> int -> unit = "power_take_turns"
(** The first one does so many steps, then the second one, and after that both go on as they like. If one waits for the other its turn is over. *)

external safe : int -> unit = "power_safe"

external broken : bool -> unit = "power_broken"
(** from now on, nothing comes to the disk any more, and it says so *)

external break_after : int -> unit = "power_break_after"
(** the same for whoever does the event that is so many behind the last one, right then; for nobody if it is 0 *)

external fail_after : int -> times:int -> unit = "power_fail_after"
(** Of the times that this process tells the disk something from now on, or writes a decision, this one fails, and so many in a row. What the file had not
    brought to the disk by then may be lost, and nobody says so again. *)

external refuse_after : int -> times:int -> is_full:bool -> unit = "power_refuse_after"
(** Of the writes of this process from now on the system refuses this one, and so many in a row, because the disk is full or because it cannot. Nothing of what
    is refused is there. *)

external refusals : unit -> int = "power_refusals"
(** how many it has refused, and now that is over *)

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

let pick l = List.nth l (Random.int (List.length l))

(* ---- what led to it ---------------------------------------------------------------------------------------------------- *)

let explain (events : event array) choices =
  let processes = ref [] in
  let number_of pid =
    if not (List.mem pid !processes) then processes := !processes @ [ pid ];
    1 + Option.get (List.find_index (Int.equal pid) !processes)
  in
  let what (e : event) =
    match e.what with
    | Written -> Printf.sprintf "%d bytes at %d" (String.length e.data) e.at
    | Order_begun -> "in order, please"
    | Order_done -> Printf.sprintf "in order is what it had at %d" e.at
    | Sync_begun -> "to the disk, please"
    | Sync_done -> Printf.sprintf "on the disk is what it had at %d" e.at
    | Sent -> "sent"
    | Failed -> Printf.sprintf "nobody knows whether the disk has what it had at %d" e.at
    | Names_done -> "the names beside it are sent"
    | Removed -> "removed"
    | Safe -> Printf.sprintf "somebody was told that %d is safe" e.at
  in
  let line k (e : event) = Printf.sprintf "%5d  process %d  %-36s %s" k (number_of e.by) e.name (what e) in
  let lines = Array.to_list (Array.mapi line events) in
  let lines = List.filteri (fun k _ -> k >= Array.length events - 500) lines in
  let left = if choices = [] then [] else "Then the power failed, and this is left:" :: List.rev choices in
  String.concat "\n" (("This was done:" :: lines) @ left @ [ "" ])

let last = ref (fun () -> "")

(* If this fails, it says what the last power failure came after, and what that has left. *)
let explained f =
  match f () with
  | it -> it
  | exception e ->
    let from = Printexc.get_raw_backtrace () in
    prerr_string (!last ());
    flush stderr;
    Printexc.raise_with_backtrace e from

(* The same without a power failure. *)
let explained_by events f = last := (fun () -> explain events []); explained f

(* ---- what comes before what ------------------------------------------------------------------------------------------------- *)

let from_the_start = -1
let never = max_int

(* The name that a file has in the end. *)
let name_of e = if e.file = New then String.sub e.name 0 (String.length e.name - String.length "new.mdb") ^ "data.mdb" else e.name

(* For each event the number of another one: whatever comes behind that one gets to the disk later. What was not even sent when its file has failed never is
   certain, for the system may take it for done then, and say the next time that all is well. *)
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
    let make name = let it = first_of begun (List.filter (fun k -> is k && name_of events.(k) = name) all) in Hashtbl.replace known name it; it in
    fun name -> match Hashtbl.find_opt known name with Some it -> it | None -> make name
  in
  let begun k = events.(k).at in
  let of_any = first_of begun (List.filter is_done all) in
  let of_file = of_each_file is_done begun in
  let next what = of_each_file (fun k -> events.(k).what = what) Fun.id in
  let sent = next Sent and failed = next Failed in
  let one k (e : event) =
    match e.what with
    | Written ->
      let name = name_of e in
      let sent = (sent name).(k) and by_itself = (of_file name).(k) in
      if min sent by_itself > (failed name).(k) then never else min by_itself (if sent = never then never else of_any.(sent))
    | Names_done -> of_any.(k)
    | _ -> never
  in
  Array.mapi one events

(* ---- what is left of it ------------------------------------------------------------------------------------------------- *)

let sector = 512
let sectors size = (size + sector - 1) / sector

(* files that are gone, and whose places on the disk others may have *)
let leftovers : (string * string) list ref = ref []
let kind_of name = let last = Filename.basename name in if String.starts_with ~prefix:"commit-" last then "commit" else last

(* The disk writes by the sector. While it has not been told to be done, it may have any of the states that a sector was in
   since: what the file had there at some moment. If it is at work just then, a sector may be torn, and have a part of an earlier
   one. A sector that is new to the file has what others left in it before. When the disk is told to keep the order, nothing
   that comes later is there before all that came earlier, to this file and to all that were sent to the disk. [`Worst]: only
   what is certain is there. [`Gone]: the same without the files that were removed. [`Best]: everything is.

   The files are known by their names, and what comes back are those that are there. *)
let left_of how (before : (string * string) list) (events : event array) =
  let pick l = match how with `Any -> pick l | `Worst | `Gone -> List.hd l | `Best -> List.nth l (List.length l - 1) in
  let choices = ref [] in
  let say format = Printf.ksprintf (fun s -> choices := ("  " ^ s) :: !choices) format in
  last := (fun () -> explain events !choices);
  let n = Array.length events in
  (* where something begins and where it is done *)
  let spans done_ = List.filter_map (fun k -> let e = events.(k) in if e.what = done_ then Some (name_of e, e.at, k) else None) (List.init n Fun.id) in
  let orders = spans Order_done and syncs = spans Sync_done and sent = spans Sent in
  let told = List.fold_left (fun m (_, from, _) -> max m from) (-1) syncs in
  let sure, open_ = List.partition (fun (_, _, over) -> over < told) orders in
  let some = pick [ 0; Random.int (List.length open_ + 1); List.length open_ ] in
  let kept = sure @ List.filteri (fun k _ -> k < some) open_ and not_kept = List.filteri (fun k _ -> k >= some) open_ in
  let most = match not_kept with (_, _, over) :: _ -> over | [] -> n in
  if most < n then say "nothing from %d on" most;
  let in_order = List.fold_left (fun m (_, from, _) -> max m from) told kept in
  let certain = kept @ syncs @ List.filter (fun (_, _, over) -> over < in_order) sent in
  let least which = List.fold_left (fun m (file, from, _) -> if file = which then max m from else m) 0 certain in
  let is_lost =
    let fails = List.filter (fun k -> events.(k).what = Failed) (List.init n Fun.id) in
    let certain = if fails = [] then [||] else certain_after events in
    let has_failed k = List.exists (fun f -> f > k && name_of events.(f) = name_of events.(k)) fails in
    let one k e = e.what = Written && certain.(k) = never && has_failed k && match how with `Best -> false | `Worst | `Gone -> true | `Any -> Random.bool () in
    let all = if fails = [] then [||] else Array.mapi one events in
    fun k -> all <> [||] && all.(k)
  in
  let remembered f =
    let known = Hashtbl.create 64 in
    fun k -> match Hashtbl.find_opt known k with Some u -> u | None -> let u = f k in Hashtbl.replace known k u; u
  in
  let share = Random.int 101 in
  let some least _ = if Random.int 100 < share then most else least in
  (* up to where a sector has what was written to it *)
  let until least =
    match pick [ `None; `Sectors; `Pages; `Moments; `First; `All ] with
    | `None -> ("nothing", fun _ -> least)
    | `All -> ("everything", fun _ -> most)
    | `Sectors -> ("some sectors", remembered (some least))
    | `Pages -> let page = remembered (some least) in ("some pages", fun k -> page (k / 8))
    | `Moments -> ("sectors of any moment", remembered (fun _ -> least + Random.int (most - least + 1)))
    (* the first pages are the ones that lead to the others *)
    | `First -> ("the first pages", fun k -> if k < 16 then most else least)
  in
  let seen = Array.sub events 0 most in
  let touches what which e = e.what = what && name_of e = which in
  (* The names of a directory are certain when they were sent, and after that something else was synced, or put in order and that is kept. A new data file
     has another one until it is whole. *)
  let has_name which =
    let of_its_directory e = e.what = Names_done && Filename.dirname e.name = Filename.dirname which in
    let is_certain from = Array.exists Fun.id (Array.mapi (fun k e -> k > from && k < in_order && of_its_directory e) events) in
    match (Array.find_index (touches Removed which) seen, Array.find_index (touches Written which) seen) with
    | Some gone, _ -> (not (is_certain gone)) && how <> `Gone && pick [ true; false ]
    | None, since ->
      List.mem_assoc which before || Option.fold ~none:false ~some:is_certain since || (Array.exists (fun e -> e.name = which) seen && pick [ false; true ])
  in
  let written = List.filter_map (fun e -> if e.what = Written then Some (name_of e) else None) (Array.to_list seen) in
  let known = List.sort_uniq String.compare (List.map fst before @ written) in
  let start which = Option.value ~default:"" (List.assoc_opt which before) in
  let writes which = List.filter (fun k -> touches Written which seen.(k) && not (is_lost k)) (List.init most Fun.id) in
  let ends which writes below =
    List.fold_left (fun m k -> if k < below then max m (seen.(k).at + String.length seen.(k).data) else m) (String.length (start which)) writes
  in
  (* What a file has if each of its sectors was written for the last time when it had all that came [until] then. What is [certain] was no other file's. *)
  let image which writes ~old ~certain until =
    let b = Bytes.make (sectors (ends which writes most) * sector) '\000' and is_its_own = Hashtbl.create 64 in
    Bytes.blit_string old 0 b 0 (min (Bytes.length b) (String.length old));
    Bytes.fill b 0 (certain * sector) '\000';
    Bytes.blit_string (start which) 0 b 0 (String.length (start which));
    let write k =
      let { at; data; _ } = seen.(k) in
      let over = at + String.length data in
      for s = at / sector to sectors over - 1 do
        if k < until s then begin
          if s >= certain && not (Hashtbl.mem is_its_own s) then begin Hashtbl.replace is_its_own s (); Bytes.fill b (s * sector) sector '\000' end;
          let from = max at (s * sector) in
          Bytes.blit_string data (from - at) b from (min over ((s + 1) * sector) - from)
        end
      done
    in
    List.iter write writes;
    b
  in
  let old_ones which =
    let is_like name = kind_of name = kind_of which in
    let whole name () = Bytes.unsafe_to_string (image name (writes name) ~old:"" ~certain:0 (Fun.const most)) in
    List.filter_map (fun name -> if name <> which && is_like name then Some (name, whole name) else None) known
    @ List.filter_map (fun (name, s) -> if is_like name then Some ("an old " ^ name, Fun.const s) else None) !leftovers
  in
  let file which =
    if not (has_name which) then begin say "no %s" which; None end
    else begin
      let least = least which and writes = writes which in
      let short = ends which writes least and long = ends which writes most in
      let size = pick [ short; short + (Random.int (((long - short) / sector) + 1) * sector); long; long ] in
      let some, until = until least in
      let from, old = pick (("nothing", Fun.const "") :: ("ones", fun () -> String.make long '\255') :: old_ones which) in
      let image = image which writes ~old:(old ()) ~certain:(sectors short) in
      let b = image until in
      let torn = if how = `Any then pick [ 0; 10; 50 ] else 0 in
      if torn > 0 then begin
        let earlier = image (remembered (fun s -> if Random.bool () then least else least + Random.int (until s - least + 1))) in
        let tear s =
          let from = s * sector in
          let cut = Random.int (min sector (long - from) + 1) in
          if Random.bool () then Bytes.blit earlier from b from cut else Bytes.blit earlier (from + cut) b (from + cut) (sector - cut)
        in
        for s = 0 to sectors long - 1 do if until s > least && Random.int 100 < torn then tear s done
      end;
      say "%s: %d bytes, what it had at %d and %s that came later (%d%% torn) in the place of %s" which size least some torn from;
      Some (which, Bytes.sub_string b 0 size)
    end
  in
  List.filter_map file known

let read_file path = if Sys.file_exists path then Some (In_channel.with_open_bin path In_channel.input_all) else None

(* one that somebody is just taking away is none *)
let is_directory path = try Sys.is_directory path with Sys_error _ -> false

(* those of a database, or of all that lie in this directory *)
let rec names dir =
  let one name = if is_directory (Filename.concat dir name) then List.map (Filename.concat name) (names (Filename.concat dir name)) else [ name ] in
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
