type parts = { year : int; month : int; day : int; hour : int; minute : int; second : int; millisecond : int }
type zone = { ahead : int64 -> int; is_summer : int64 -> bool }

let day_ms = 86_400_000L
let fdiv a b = if a >= 0 then a / b else ((a + 1) / b) - 1
let fmod a b = a - (b * fdiv a b)
let fdiv64 a b = if a >= 0L then Int64.div a b else Int64.pred (Int64.div (Int64.succ a) b)
let fmod64 a b = let n = Int64.rem a b in if n < 0L then Int64.add n b else n

(* days since 1970-01-01, by the 400-year cycle that begins on a 1 March *)
let days_of year month day =
  let year = year + fdiv (month - 1) 12 and month = fmod (month - 1) 12 + 1 in
  let y = if month <= 2 then year - 1 else year in
  let era = fdiv y 400 in
  let yoe = y - (era * 400) in
  let doy = (((153 * (if month > 2 then month - 3 else month + 9)) + 2) / 5) + day - 1 in
  (era * 146097) + ((yoe * 365) + (yoe / 4) - (yoe / 100) + doy) - 719468

let civil days =
  let z = days + 719468 in
  let era = fdiv z 146097 in
  let doe = z - (era * 146097) in
  let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let month = if mp < 10 then mp + 3 else mp - 9 in
  (yoe + (era * 400) + (if month <= 2 then 1 else 0), month, doy - (((153 * mp) + 2) / 5) + 1)

let fixed ahead = { ahead = (fun _ -> ahead); is_summer = (fun _ -> false) }
let utc = fixed 0
let unlinked code what hook = Refused.unlinked code what ("Burrow_system.install (), or set Query.Calendar." ^ hook)
let zones : (string -> zone option) ref = ref (fun _ -> unlinked 40485 "time zones" "zones")
let now = ref (fun () -> unlinked 2 "clock" "now")

(* those of one second count up *)
let last = Atomic.make (0, 0)

let rec timestamp () =
  let t = Int64.to_int (Int64.div (!now ()) 1000L) in
  let was = Atomic.get last in
  let i = if fst was = t then snd was + 1 else 1 in
  if Atomic.compare_and_set last was (t, i) then Bson.Timestamp { t; i } else timestamp ()

let stamp doc =
  let empty (name, (v : Bson.t)) = match v with Timestamp { t = 0; i = 0 } -> name <> "_id" | _ -> false in
  match (doc : Bson.t) with
  | Document fields when List.exists empty fields -> Bson.Document (List.map (fun ((name, _) as f) -> if empty f then (name, timestamp ()) else f) fields)
  | _ -> doc

(* [+02], [+0230] or [+02:30] *)
let offset name =
  let part at n = String.sub name at n in
  let digits = match String.length name with 3 -> part 1 2 ^ "00" | 5 -> part 1 4 | 6 when name.[3] = ':' -> part 1 2 ^ part 4 2 | _ -> "" in
  if digits = "" || not (String.for_all (fun c -> c >= '0' && c <= '9') digits) then None
  else
    let n = int_of_string digits in
    let minutes = (n / 100 * 60) + (n mod 100) in
    Some (if minutes = 0 then utc else fixed ((if name.[0] = '-' then -minutes else minutes) * 60_000))

let zone name =
  let found =
    match name with
    | "UTC" -> Some utc
    | "GMT" | "Etc/UTC" -> Some (fixed 0)
    | _ when name <> "" && (name.[0] = '+' || name.[0] = '-') -> offset name
    | _ -> !zones name
  in
  match found with Some z -> z | None -> Refused.refuse 40485 "there is no time zone '%s'" name

(* Where clocks are put forward some times are never shown, and what they would have shown without that is meant. Where they are put
   back a time is shown twice. East of Greenwich MongoDB means the second, unless that is in winter and [from] in summer; west of it
   the first, unless that is in summer and [from] in winter. *)
let global ~from zone local =
  let if_ahead ms = Int64.sub local (Int64.of_int ms) in
  let before = zone.ahead (Int64.sub local day_ms) and after = zone.ahead (Int64.add local day_ms) in
  if before = after then if_ahead before
  else
    let less = Int.min before after and more = Int.max before after in
    let first = if_ahead more and second = if_ahead less in
    let is_first () =
      let summer = zone.is_summer from in
      if less >= 0 then summer && not (zone.is_summer second) else summer || not (zone.is_summer first)
    in
    if zone.ahead first = more && (zone.ahead second <> less || is_first ()) then first else second

(* the day that it is in the zone, and the milliseconds since it began there *)
let split zone ms =
  let time = Int64.to_int (fmod64 ms day_ms) + zone.ahead ms in
  (Int64.to_int (fdiv64 ms day_ms) + fdiv time 86_400_000, fmod time 86_400_000)

let start_of days = Int64.mul (Int64.of_int days) day_ms

let parts zone ms =
  let days, t = split zone ms in
  let year, month, day = civil days in
  { year; month; day; hour = t / 3_600_000; minute = t / 60_000 mod 60; second = t / 1000 mod 60; millisecond = t mod 1000 }

let of_parts zone p =
  let ( + ) = Int64.add and ( * ) n size = Int64.mul (Int64.of_int n) size in
  global ~from:0L zone (start_of (days_of p.year p.month p.day) + (p.hour * 3_600_000L) + (p.minute * 60_000L) + (p.second * 1000L) + (p.millisecond * 1L))

(* ---- weeks ------------------------------------------------------------------------------- *)

let day zone ms = fst (split zone ms)

(* from 0, Sunday *)
let weekday days = fmod (days + 4) 7
let iso_weekday days = fmod (weekday days - 1) 7 + 1
let day_of_week zone ms = weekday (day zone ms) + 1
let iso_day_of_week zone ms = iso_weekday (day zone ms)

let day_of_year zone ms =
  let days = day zone ms in
  let year, _, _ = civil days in
  days - days_of year 1 1 + 1

let week zone ms = (day_of_year zone ms + 7 - day_of_week zone ms) / 7

let iso_week zone ms =
  let days = day zone ms in
  (* the Thursday of a week decides its year *)
  let thursday = days - iso_weekday days + 4 in
  let year, _, _ = civil thursday in
  (((thursday - days_of year 1 1) / 7) + 1, year)

let days_of_iso year week day =
  let fourth = days_of year 1 4 in
  fourth - iso_weekday fourth + (7 * (week - 1)) + day

(* ---- units of time ------------------------------------------------------------------------- *)

type unit_ = Year | Quarter | Month | Week | Day | Hour | Minute | Second | Millisecond

let unit_ = function
  | "year" -> Year
  | "quarter" -> Quarter
  | "month" -> Month
  | "week" -> Week
  | "day" -> Day
  | "hour" -> Hour
  | "minute" -> Minute
  | "second" -> Second
  | "millisecond" -> Millisecond
  | s -> Refused.refuse 9 "there is no unit '%s'" s

(* in months, in days or in milliseconds *)
let size = function
  | Year -> 12L
  | Quarter -> 3L
  | Week -> 7L
  | Hour -> 3_600_000L
  | Minute -> 60_000L
  | Second -> 1000L
  | Month | Day | Millisecond -> 1L

(* more of them than this MongoDB does not even try to add *)
let most = function
  | Year -> 584_942_417L
  | Quarter -> 2_339_769_671L
  | Month -> 7_019_309_015L
  | Week -> 30_500_568_904L
  | Day -> 213_503_982_334L
  | Hour -> 5_124_095_576_039L
  | Minute -> 307_445_734_562_399L
  | Second -> 18_446_744_073_743_999L
  | Millisecond -> Int64.max_int

(* It counts seconds there: a date has to be in one that is whole. *)
let earliest = -9_223_372_036_854_775_000L

let sum ~overflow a b =
  let n = Int64.add a b in
  if Int64.logand (Int64.logxor a n) (Int64.logxor b n) < 0L then overflow () else n

let product ~overflow a b = if Int64.abs a > Int64.div Int64.max_int b then overflow () else Int64.mul a b
let unrepresentable code () = Refused.refuse code "the date is out of range"

let add zone unit amount ms =
  let overflow = unrepresentable 5166406 in
  let checked ms = if ms < earliest then overflow () else ms in
  let size = size unit in
  if unit <> Millisecond && (amount > most unit || amount < Int64.neg (most unit)) then
    Refused.refuse 5976500 "%Ld is too much to add" amount;
  let on_another_day move =
    let days, time = split zone ms and ahead = zone.ahead ms in
    let same = sum ~overflow (product ~overflow (move days) day_ms) (Int64.of_int (time - ahead)) in
    checked (if amount = 0L then ms else global ~from:ms zone (Int64.add same (Int64.of_int ahead)))
  in
  match unit with
  | Millisecond -> sum ~overflow:(unrepresentable 159) ms amount
  | Hour | Minute | Second -> checked (sum ~overflow ms (product ~overflow amount size))
  | Week | Day -> on_another_day (fun days -> Int64.add (Int64.of_int days) (Int64.mul amount size))
  | Year | Quarter | Month ->
    on_another_day (fun days ->
        let year, month, day = civil days in
        let months = Int64.add (Int64.mul amount size) (Int64.of_int ((12 * year) + month - 1)) in
        let year = Int64.to_int (fdiv64 months 12L) and month = Int64.to_int (fmod64 months 12L) + 1 in
        (* a day that the month does not have is its last one *)
        Int64.of_int (min (days_of year month day) (days_of year (month + 1) 1 - 1)))

(* ---- since 2000 ------------------------------------------------------------------------------ *)

(* Units are counted from the beginning of 2000, and weeks from the first that begins in it. *)
let origin unit ~week_start =
  let first = days_of 2000 1 1 in
  match unit with Week -> first + fmod (week_start - weekday first) 7 | _ -> first

(* the year, the quarter, the month, the week or the day *)
let index unit ~week_start days =
  let n = match unit with Year | Quarter | Month -> let year, month, _ = civil days in (12 * (year - 2000)) + month - 1 | _ -> days - origin unit ~week_start in
  fdiv64 (Int64.of_int n) (size unit)

let is_clock = function Hour | Minute | Second | Millisecond -> true | _ -> false

let diff zone unit ~week_start a b =
  if not (is_clock unit) then Int64.sub (index unit ~week_start (day zone b)) (index unit ~week_start (day zone a))
  else
    let size = size unit and ahead_a = Int64.of_int (zone.ahead a) and ahead_b = Int64.of_int (zone.ahead b) in
    let apart a b = Int64.sub (fdiv64 b size) (fdiv64 a size) in
    let n = apart a b in
    if Int64.logand (Int64.logxor a b) (Int64.logxor b n) < 0L then unrepresentable 5166308 ();
    (* units begin where clocks in the zone show that, but clocks that were put forward make no hour more *)
    let local ms ahead = Int64.add (fmod64 ms size) ahead in
    Int64.sub (Int64.add n (apart (local a ahead_a) (local b ahead_b))) (Int64.div (Int64.sub ahead_b ahead_a) size)

let trunc zone unit ~bin ~week_start =
  let start = global ~from:0L zone (start_of (origin unit ~week_start)) in
  if is_clock unit then
    let overflow = unrepresentable 5439002 in
    let bin = product ~overflow bin (size unit) in
    fun ms ->
      let since = sum ~overflow:(unrepresentable 5439000) ms (Int64.neg start) in
      sum ~overflow ms (Int64.neg (fmod64 since bin))
  else begin
    if bin > 100_000_000_000L then Refused.refuse 5439006 "%Ld is too much for one bin" bin;
    fun ms -> add zone unit (Int64.mul (fdiv64 (index unit ~week_start (day zone ms)) bin) bin) start
  end
