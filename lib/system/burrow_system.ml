open Burrow_core.Query

(* ---- the rule for all years after the last known change: CET-1CEST,M3.5.0,M10.5.0/3 ------------ *)

type day = Month_week of int * int * int | Julian of int | Zero_based of int

type clocks = { ahead : int; is_summer : bool }  (** in seconds *)

type rule = { standard : int; summer : (int * (day * int) * (day * int)) option }

exception No

let parse_rule s =
  let n = String.length s in
  let pos = ref 0 in
  let peek () = if !pos < n then s.[!pos] else '\000' in
  let accept c = peek () = c && (incr pos; true) in
  let expect c = if not (accept c) then raise No in
  let number () =
    let start = !pos in
    while (match peek () with '0' .. '9' -> true | _ -> false) do incr pos done;
    if !pos = start then raise No;
    int_of_string (String.sub s start (!pos - start))
  in
  let name () =
    if accept '<' then (while not (accept '>') do if !pos >= n then raise No; incr pos done)
    else while (match peek () with 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false) do incr pos done
  in
  let time () =
    let sign = if accept '-' then -1 else (ignore (accept '+'); 1) in
    let h = number () in
    let m = if accept ':' then number () else 0 in
    let s = if accept ':' then number () else 0 in
    sign * ((h * 3600) + (m * 60) + s)
  in
  let day () =
    let d =
      if accept 'M' then begin
        let m = number () in
        expect '.';
        let w = number () in
        expect '.';
        Month_week (m, w, number ())
      end
      else if accept 'J' then Julian (number ())
      else Zero_based (number ())
    in
    (d, if accept '/' then time () else 7200)
  in
  name ();
  (* POSIX counts west as positive *)
  let standard = -time () in
  let summer =
    if !pos >= n then None
    else begin
      name ();
      let ahead = match peek () with ',' -> standard + 3600 | _ -> -time () in
      expect ',';
      let from = day () in
      expect ',';
      Some (ahead, from, day ())
    end
  in
  { standard; summer }

(* seconds since 1970 at the start of a day *)
let midnight year month day =
  Int64.to_int
    (Int64.div (Calendar.of_parts Calendar.utc { year; month; day; hour = 0; minute = 0; second = 0; millisecond = 0 }) 1000L)

let leap y = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0

let moment year (day, time) =
  let start =
    match day with
    | Zero_based d -> midnight year 1 (d + 1)
    | Julian d -> midnight year 1 (if leap year && d >= 60 then d + 1 else d)
    | Month_week (m, w, weekday) ->
      let first = midnight year m 1 in
      let first_day = (((first / 86400) + 4) mod 7 + 7) mod 7 in
      let day = 1 + ((weekday - first_day + 7) mod 7) + (7 * (w - 1)) in
      let next = if m = 12 then midnight (year + 1) 1 1 else midnight year (m + 1) 1 in
      let days = (next - first) / 86400 in
      first + (86400 * ((if day > days then day - 7 else day) - 1))
  in
  start + time

let by_rule rule at =
  match rule.summer with
  | None -> { ahead = rule.standard; is_summer = false }
  | Some (ahead, from, until) ->
    let year = (Calendar.parts Calendar.utc (Int64.mul (Int64.of_int (at + rule.standard)) 1000L)).year in
    let a = moment year from - rule.standard and b = moment year until - ahead in
    let is_summer = if a < b then at >= a && at < b else at >= a || at < b in
    { ahead = (if is_summer then ahead else rule.standard); is_summer }

(* ---- the file ------------------------------------------------------------------------------------- *)

type file = { changes : int array; clocks : clocks array; first : clocks; rule : rule option }

let parse s =
  let int32 at = Int32.to_int (String.get_int32_be s at) in
  let header at =
    if String.sub s at 4 <> "TZif" then raise No;
    let count i = int32 (at + 20 + (4 * i)) in
    (count 0, count 1, count 2, count 3, count 4, count 5)
  in
  let size (utc, std, leaps, times, types, chars) width = 44 + (times * (width + 1)) + (types * 6) + chars + (leaps * (width + 4)) + std + utc in
  let at, width = if s.[4] >= '2' then (size (header 0) 4, 8) else (0, 4) in
  let ((_, _, _, times, types, _) as counts) = header at in
  let data = at + 44 in
  let clocks i =
    if i >= types then raise No;
    let at = data + (times * (width + 1)) + (6 * i) in
    { ahead = int32 at; is_summer = s.[at + 4] <> '\000' }
  in
  let changes = Array.init times (fun i -> if width = 8 then Int64.to_int (String.get_int64_be s (data + (8 * i))) else int32 (data + (4 * i))) in
  let after = Array.init times (fun i -> clocks (Char.code s.[data + (times * width) + i])) in
  let rule =
    if width = 4 then None
    else
      let from = at + size counts 8 + 1 in
      match String.index_from_opt s from '\n' with
      | Some until when until > from -> ( try Some (parse_rule (String.sub s from (until - from))) with No -> None)
      | _ -> None
  in
  { changes; clocks = after; first = clocks 0; rule }

let clocks z at =
  let n = Array.length z.changes in
  if n = 0 || at >= z.changes.(n - 1) then
    match z.rule with Some rule -> by_rule rule at | None -> if n = 0 then z.first else z.clocks.(n - 1)
  else if at < z.changes.(0) then z.first
  else
    let rec go lo hi = if hi - lo <= 1 then z.clocks.(lo) else let mid = (lo + hi) / 2 in if at >= z.changes.(mid) then go mid hi else go lo mid in
    go 0 n

let folders = ref [ "/usr/share/zoneinfo"; "/usr/lib/zoneinfo"; "/usr/share/lib/zoneinfo"; "/etc/zoneinfo" ]
let look_in folder = folders := folder :: !folders

(* the disk of a Mac does not tell "europe" from "Europe", but MongoDB does *)
let rec is_spelled folder = function
  | [] -> true
  | part :: rest -> Array.mem part (Sys.readdir folder) && is_spelled (Filename.concat folder part) rest

let read name =
  (* the name comes with a query: nothing but Region/City *)
  let plain = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '+' | '/' -> true | _ -> false in
  if name = "" || name.[0] = '/' || not (String.for_all plain name) then None
  else
    List.find_map
      (fun folder ->
        try
          if not (is_spelled folder (String.split_on_char '/' name)) then None
          else Some (parse (In_channel.with_open_bin (Filename.concat folder name) In_channel.input_all))
        with Sys_error _ | No | Invalid_argument _ -> None)
      !folders

let zone_of z =
  let clocks ms = clocks z (Int64.to_int (if ms < 0L then Int64.pred (Int64.div (Int64.succ ms) 1000L) else Int64.div ms 1000L)) in
  { Calendar.ahead = (fun ms -> 1000 * (clocks ms).ahead); is_summer = (fun ms -> (clocks ms).is_summer) }

(* ---- all changes that there are, for whoever looks for that of very many dates ---- *)

(* Those that come by the rule are told for so long. *)
let last_year = 2099

(* A rule looks at the year in the time without summer: so something can happen when that begins, too. *)
let by_rule_until last rule =
  match rule.summer with
  | None -> []
  | Some (ahead, from, until) ->
    let first = (Calendar.parts Calendar.utc (Int64.mul (Int64.of_int last) 1000L)).year - 1 in
    let changes i =
      let year = first + i in
      [ midnight year 1 1 - rule.standard; moment year from - rule.standard; moment year until - ahead ]
    in
    List.sort_uniq Int.compare (List.filter (fun at -> at > last) (List.concat (List.init (Int.max 0 (last_year - first + 1)) changes)))

(* None if there is a rule for all times, for then there is no first change. *)
let changes z =
  let n = Array.length z.changes in
  let is_over = match z.rule with Some { summer = Some _; _ } -> false | _ -> true in
  if n = 0 && not is_over then None
  else
    let later = match z.rule with Some rule when n > 0 -> by_rule_until z.changes.(n - 1) rule | _ -> [] in
    (* the first one of some files is older than the world *)
    let since at = if at < -0x20_0000_0000_0000 then Int64.min_int else Int64.mul (Int64.of_int at) 1000L in
    let change from (clocks : clocks) = (from, 1000 * clocks.ahead, clocks.is_summer) in
    let first = if n = 0 then clocks z 0 else z.first in
    (* some change only the name of the time *)
    let add all ((_, ahead, is_summer) as one) = match all with (_, a, s) :: _ when a = ahead && s = is_summer -> all | _ -> one :: all in
    let all = List.fold_left (fun all at -> add all (change (since at) (clocks z at))) [ change Int64.min_int first ] (Array.to_list z.changes @ later) in
    let until = if is_over then Formula.furthest else since (Int.max z.changes.(n - 1) (midnight last_year 12 31)) in
    Some (Formula.clocks (List.rev all) ~until)

(* a zone is read once *)
type known = { name : string; zone : Calendar.zone; changes : Formula.clocks option Burrow_core__.Once.t }

let known : known list Atomic.t = Atomic.make []

let rec remember one =
  let others = Atomic.get known in
  if not (Atomic.compare_and_set known others (one :: others)) then remember one

let zone name =
  match List.find_opt (fun one -> String.equal one.name name) (Atomic.get known) with
  | Some one -> Some one.zone
  | None ->
    let keep file =
      let one = { name; zone = zone_of file; changes = Burrow_core__.Once.make (fun () -> changes file) } in
      remember one;
      one.zone
    in
    Option.map keep (read name)

let clocks_of zone = Option.bind (List.find_opt (fun one -> one.zone == zone) (Atomic.get known)) (fun one -> Burrow_core__.Once.get one.changes)

let now () = Int64.of_float (Unix.gettimeofday () *. 1000.)

(* ---- what this process may use --------------------------------------------------------------------- *)

let memory_limit () = Control_group.memory ()

let processors =
  let there () =
    let all = Domain.recommended_domain_count () in
    Option.fold ~none:all ~some:(fun some -> Int.max 1 (Int.min all (int_of_float (Float.ceil some)))) (Control_group.processors ())
  in
  let found = Burrow_core__.Once.make there in
  fun () -> Burrow_core__.Once.get found

external watch_forks : unit -> int = "burrow_watch_forks"
external forks : unit -> int = "burrow_forks" [@@noalloc]

let () = ignore (watch_forks ())

let install () =
  Id.forks := forks;
  Calendar.zones := zone;
  Formula.clocks_of := clocks_of;
  Calendar.now := now;
  Pattern.properties := Unicode.property;
  Burrow_collation.install ()
