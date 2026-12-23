type parts = { year : int; month : int; day : int; hour : int; minute : int; second : int; millisecond : int }
type zone = int64 -> int64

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

let utc _ = 0L
let zones : (string -> zone option) ref = ref (fun _ -> None)
let now = ref (fun () -> Refused.refuse 2 "there is no clock here: set Query.Calendar.now")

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
    let ms = Int64.of_int ((if name.[0] = '-' then -minutes else minutes) * 60_000) in
    Some (if ms = 0L then utc else fun _ -> ms)

let zone name =
  let found =
    match name with
    | "UTC" -> Some utc
    | "GMT" | "Etc/UTC" -> Some (fun _ -> 0L)
    | _ when name <> "" && (name.[0] = '+' || name.[0] = '-') -> offset name
    | _ -> !zones name
  in
  match found with Some z -> z | None -> Refused.refuse 40485 "there is no time zone '%s'" name

(* Where clocks are put back a time is shown twice, and the second is meant; where they are put forward it is never shown, and what
   they would have shown without that is meant. In both cases the smaller offset counts. *)
let global zone local =
  let before = zone (Int64.sub local day_ms) and after = zone (Int64.add local day_ms) in
  if Int64.equal before after then Int64.sub local before
  else
    let less, more = if Int64.compare before after < 0 then (before, after) else (after, before) in
    let shown offset = Int64.equal (zone (Int64.sub local offset)) offset in
    Int64.sub local (if shown more && not (shown less) then more else less)

(* the day that it is in the zone, and the milliseconds since it began there *)
let split zone ms =
  let time = Int64.to_int (fmod64 ms day_ms) + Int64.to_int (zone ms) in
  (Int64.to_int (fdiv64 ms day_ms) + fdiv time 86_400_000, fmod time 86_400_000)

let start_of days = Int64.mul (Int64.of_int days) day_ms

let parts zone ms =
  let days, t = split zone ms in
  let year, month, day = civil days in
  { year; month; day; hour = t / 3_600_000; minute = t / 60_000 mod 60; second = t / 1000 mod 60; millisecond = t mod 1000 }

let of_parts zone p =
  let ( + ) = Int64.add and ( * ) n size = Int64.mul (Int64.of_int n) size in
  global zone (start_of (days_of p.year p.month p.day) + (p.hour * 3_600_000L) + (p.minute * 60_000L) + (p.second * 1000L) + (p.millisecond * 1L))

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
    let days, time = split zone ms and offset = zone ms in
    (* a time that is shown twice is the one with the offset of the date we come from *)
    let same = sum ~overflow (product ~overflow (move days) day_ms) (Int64.sub (Int64.of_int time) offset) in
    checked (if Int64.equal (zone same) offset then same else global zone (Int64.add same offset))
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
    let size = size unit and offset_a = zone a and offset_b = zone b in
    let apart a b = Int64.sub (fdiv64 b size) (fdiv64 a size) in
    let n = apart a b in
    if Int64.logand (Int64.logxor a b) (Int64.logxor b n) < 0L then unrepresentable 5166308 ();
    (* units begin where clocks in the zone show that, but clocks that were put forward make no hour more *)
    let local ms offset = Int64.add (fmod64 ms size) offset in
    Int64.sub (Int64.add n (apart (local a offset_a) (local b offset_b))) (Int64.div (Int64.sub offset_b offset_a) size)

let trunc zone unit ~bin ~week_start =
  let start = global zone (start_of (origin unit ~week_start)) in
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
