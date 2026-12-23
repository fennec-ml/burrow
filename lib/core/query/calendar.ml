type parts = { year : int; month : int; day : int; hour : int; minute : int; second : int; millisecond : int }
type zone = int64 -> int64

let day_ms = 86_400_000L
let fdiv a b = if a >= 0 then a / b else ((a + 1) / b) - 1
let fmod a b = a - (b * fdiv a b)
let fdiv64 a b = if a >= 0L then Int64.div a b else Int64.pred (Int64.div (Int64.succ a) b)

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

let zone name =
  let digits s = String.for_all (fun c -> c >= '0' && c <= '9') s in
  let offset sign h m =
    if digits h && digits m then
      let ms = Int64.of_int (sign * ((int_of_string h * 60) + int_of_string m) * 60_000) in
      Some (fun _ -> ms)
    else None
  in
  let n = String.length name in
  let fixed =
    match name with
    | "UTC" | "GMT" | "Z" | "Etc/UTC" -> Some utc
    | _ when n > 0 && (name.[0] = '+' || name.[0] = '-') -> (
      let sign = if name.[0] = '-' then -1 else 1 in
      match n with
      | 3 -> offset sign (String.sub name 1 2) "00"
      | 5 -> offset sign (String.sub name 1 2) (String.sub name 3 2)
      | 6 when name.[3] = ':' -> offset sign (String.sub name 1 2) (String.sub name 4 2)
      | _ -> None)
    | _ -> !zones name
  in
  match fixed with Some z -> z | None -> Refused.refuse 40485 "unrecognized time zone identifier: \"%s\"" name

let local zone ms = Int64.add ms (zone ms)

(* the offset at the time itself, which is only known once the offset is *)
let global zone ms = Int64.sub ms (zone (Int64.sub ms (zone ms)))

let split ms =
  let days = fdiv64 ms day_ms in
  (Int64.to_int days, Int64.to_int (Int64.sub ms (Int64.mul days day_ms)))

let local_parts ms =
  let days, t = split ms in
  let year, month, day = civil days in
  { year; month; day; hour = t / 3_600_000; minute = t / 60_000 mod 60; second = t / 1000 mod 60; millisecond = t mod 1000 }

let local_ms p =
  let ( + ) = Int64.add and ( * ) = Int64.mul and i = Int64.of_int in
  (i (days_of p.year p.month p.day) * day_ms) + (i p.hour * 3_600_000L) + (i p.minute * 60_000L) + (i p.second * 1000L)
  + i p.millisecond

let parts zone ms = local_parts (local zone ms)
let of_parts zone p = global zone (local_ms p)
let weekday days = fmod (days + 4) 7
let day_of_week zone ms = weekday (fst (split (local zone ms))) + 1

let day_of_year zone ms =
  let days = fst (split (local zone ms)) in
  let year, _, _ = civil days in
  days - days_of year 1 1 + 1

let week zone ms = (day_of_year zone ms + 6 - (day_of_week zone ms - 1)) / 7

let iso_week zone ms =
  let days = fst (split (local zone ms)) in
  (* the Thursday of the week decides the year *)
  let thursday = days - fmod (weekday days + 6) 7 + 3 in
  let year, _, _ = civil thursday in
  (((thursday - days_of year 1 1) / 7) + 1, year)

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
  | s -> Refused.refuse 9 "unknown time unit value: %s" s

let fixed = function Hour -> 3_600_000L | Minute -> 60_000L | Second -> 1000L | _ -> 1L

let add zone unit_ amount ms =
  let months n =
    let p = parts zone ms in
    let first = days_of p.year (p.month + n) 1 in
    let length = days_of p.year (p.month + n + 1) 1 - first in
    of_parts zone { p with month = p.month + n; day = min p.day length }
  in
  let days n = global zone (Int64.add (local zone ms) (Int64.mul n day_ms)) in
  match unit_ with
  | Year -> months (12 * Int64.to_int amount)
  | Quarter -> months (3 * Int64.to_int amount)
  | Month -> months (Int64.to_int amount)
  | Week -> days (Int64.mul 7L amount)
  | Day -> days amount
  | u -> Int64.add ms (Int64.mul amount (fixed u))

(* which year, week or hour a local time falls in, counted from 2000 *)
let index unit_ ~week_start ms =
  let days, _ = split ms in
  let since = days - days_of 2000 1 1 in
  let months () = let y, m, _ = civil days in ((y - 2000) * 12) + m - 1 in
  match unit_ with
  | Year -> Int64.of_int (fdiv (months ()) 12)
  | Quarter -> Int64.of_int (fdiv (months ()) 3)
  | Month -> Int64.of_int (months ())
  | Week ->
    let first = fmod (week_start - weekday (days_of 2000 1 1)) 7 in
    Int64.of_int (fdiv (since - first) 7)
  | Day -> Int64.of_int since
  | u -> fdiv64 (Int64.sub ms (Int64.mul (Int64.of_int (days_of 2000 1 1)) day_ms)) (fixed u)

let diff zone unit_ ~week_start a b =
  Int64.sub (index unit_ ~week_start (local zone b)) (index unit_ ~week_start (local zone a))

let trunc zone unit_ ~bin ~week_start ms =
  let bin64 = Int64.of_int bin in
  let i = Int64.mul (fdiv64 (index unit_ ~week_start (local zone ms)) bin64) bin64 in
  let start = days_of 2000 1 1 in
  let day days = Int64.mul (Int64.of_int days) day_ms in
  let n = Int64.to_int i in
  global zone
    (match unit_ with
     | Year -> day (days_of (2000 + n) 1 1)
     | Quarter -> day (days_of 2000 ((3 * n) + 1) 1)
     | Month -> day (days_of 2000 (n + 1) 1)
     | Week -> day (start + fmod (week_start - weekday start) 7 + (7 * n))
     | Day -> day (start + n)
     | u -> Int64.add (day start) (Int64.mul i (fixed u)))

let months =
  [| "January"; "February"; "March"; "April"; "May"; "June"; "July"; "August"; "September"; "October"; "November"; "December" |]

let format zone spec ms =
  let p = parts zone ms in
  let b = Buffer.create 32 in
  let add fmt = Printf.bprintf b fmt in
  let n = String.length spec in
  let rec go i =
    if i < n then
      if spec.[i] <> '%' then (Buffer.add_char b spec.[i]; go (i + 1))
      else if i + 1 >= n then Refused.refuse 18535 "Unmatched '%%' at end of format string"
      else begin
        (match spec.[i + 1] with
         | 'Y' -> add "%04d" p.year
         | 'm' -> add "%02d" p.month
         | 'd' -> add "%02d" p.day
         | 'H' -> add "%02d" p.hour
         | 'M' -> add "%02d" p.minute
         | 'S' -> add "%02d" p.second
         | 'L' -> add "%03d" p.millisecond
         | 'j' -> add "%03d" (day_of_year zone ms)
         | 'w' -> add "%d" (day_of_week zone ms)
         | 'u' -> add "%d" (fmod (day_of_week zone ms + 5) 7 + 1)
         | 'U' -> add "%02d" (week zone ms)
         | 'V' -> add "%02d" (fst (iso_week zone ms))
         | 'G' -> add "%04d" (snd (iso_week zone ms))
         | 'b' -> add "%s" (String.sub months.(p.month - 1) 0 3)
         | 'B' -> add "%s" months.(p.month - 1)
         | 'z' ->
           let m = Int64.to_int (Int64.div (zone ms) 60_000L) in
           add "%c%02d%02d" (if m < 0 then '-' else '+') (abs m / 60) (abs m mod 60)
         | 'Z' -> add "%Ld" (Int64.div (zone ms) 60_000L)
         | '%' -> add "%%"
         | c -> Refused.refuse 18536 "Invalid format character '%%%c' in format string" c);
        go (i + 2)
      end
  in
  go 0;
  Buffer.contents b

let iso ms =
  let p = parts utc ms in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ" p.year p.month p.day p.hour p.minute p.second p.millisecond

exception No

let read ?format zone_ s =
  let n = String.length s in
  let pos = ref 0 in
  let peek () = if !pos < n then s.[!pos] else '\000' in
  let accept c = peek () = c && (incr pos; true) in
  let digits ?(least = 1) most =
    let start = !pos in
    while !pos - start < most && (match peek () with '0' .. '9' -> true | _ -> false) do incr pos done;
    if !pos - start < least then raise No;
    int_of_string (String.sub s start (!pos - start))
  in
  let fraction () =
    let start = !pos in
    let v = digits 9 in
    let len = !pos - start in
    int_of_float (float_of_int v /. (10. ** float_of_int (len - 3)))
  in
  let offset () =
    match peek () with
    | '+' | '-' ->
      let start = !pos in
      incr pos;
      ignore (digits ~least:2 2);
      if accept ':' || (match peek () with '0' .. '9' -> true | _ -> false) then ignore (digits ~least:2 2);
      zone (String.sub s start (!pos - start))
    | 'Z' -> incr pos; utc
    | _ -> zone_
  in
  let month () =
    let start = !pos in
    while (match peek () with 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false) do incr pos done;
    let name = String.lowercase_ascii (String.sub s start (!pos - start)) in
    let rec find i =
      if i = 12 then raise No
      else
        let m = String.lowercase_ascii months.(i) in
        if name = m || name = String.sub m 0 3 then i + 1 else find (i + 1)
    in
    find 0
  in
  let zero = { year = 1970; month = 1; day = 1; hour = 0; minute = 0; second = 0; millisecond = 0 } in
  let valid p = p.month >= 1 && p.month <= 12 && p.day >= 1 && p.day <= 31 && p.hour < 24 && p.minute < 60 && p.second < 61 in
  try
    let p, zone =
      match format with
      | None ->
        let year = digits ~least:4 4 in
        if not (accept '-') then raise No;
        let month = digits 2 in
        let day = if accept '-' then digits 2 else 1 in
        let p = { zero with year; month; day } in
        if accept 'T' || accept ' ' then begin
          let hour = digits 2 in
          let minute = if accept ':' then digits 2 else 0 in
          let second = if accept ':' then digits 2 else 0 in
          let millisecond = if accept '.' then fraction () else 0 in
          ignore (accept ' ');
          let zone = offset () in
          ({ p with hour; minute; second; millisecond }, zone)
        end
        else (p, zone_)
      | Some spec ->
        let p = ref zero and zone = ref zone_ in
        let m = String.length spec in
        let rec go i =
          if i < m then
            if spec.[i] = '%' && i + 1 < m then begin
              (match spec.[i + 1] with
               | 'Y' -> p := { !p with year = digits ~least:4 4 }
               | 'm' -> p := { !p with month = digits 2 }
               | 'b' | 'B' -> p := { !p with month = month () }
               | 'd' -> p := { !p with day = digits 2 }
               | 'j' -> p := { !p with month = 1; day = digits 3 }
               | 'H' -> p := { !p with hour = digits 2 }
               | 'M' -> p := { !p with minute = digits 2 }
               | 'S' -> p := { !p with second = digits 2 }
               | 'L' -> p := { !p with millisecond = digits 3 }
               | 'z' | 'Z' -> zone := offset ()
               | '%' -> if not (accept '%') then raise No
               | c -> Refused.refuse 18536 "Invalid format character '%%%c' in format string" c);
              go (i + 2)
            end
            else if accept spec.[i] then go (i + 1)
            else raise No
        in
        go 0;
        (!p, !zone)
    in
    if !pos < n || not (valid { p with day = min p.day 31 }) then None else Some (of_parts zone p)
  with No -> None
