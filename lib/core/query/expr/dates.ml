open Refused
open Term

(* ---- parts that many of them have ----------------------------------------------------

   Whoever finds that a part is null raises [Exit], and then all is null. *)

let given v = if nothing v then raise_notrace Exit else v
let constants parts = List.for_all (fun (_, t) -> is_constant t) parts
let computed c parts f = combine c (List.map snd parts) (fun env -> try f env with Exit -> Null)

(* Some of them read what is constant one after the other, and look at nothing more if it is null. *)
let unless_null parts name rest =
  match part name parts with Some (Constant v) when nothing v && not (constants parts) -> Constant Null | _ -> rest ()

(* What is constant is read once. If all is, the parts are read in the order in which the whole needs them. *)
let reading c parts t read =
  let read env = read (given (value env t)) in
  if constants parts then read else once c [ t ] read

let text code op what : Bson.t -> string = function String s -> s | v -> needs code op what v

let zone c parts =
  match part "timezone" parts with
  | None -> fun _ -> Calendar.utc
  | Some t -> reading c parts t (fun v -> Calendar.zone (text 40517 c.op "a string as 'timezone'" v))

let unit c parts t = reading c parts t (fun v -> Calendar.unit_ (text 5439013 c.op "a string as 'unit'" v))

(* it only counts for weeks *)
let week_start c parts =
  let what = "the name of a day as 'startOfWeek'" in
  let day v = match Date_text.weekday (text 5439015 c.op what v) with Some day -> day | None -> needs 5439016 c.op what v in
  let start = match part "startOfWeek" parts with None -> fun _ -> 0 | Some t -> reading c parts t day in
  fun env (unit : Calendar.unit_) -> if unit = Week then start env else 0

(* ---- parts of a date --------------------------------------------------------------------- *)

let moment code op v = match instant v with Some ms -> ms | None -> needs code op "a date" v

let part_of_date read c =
  let date e = [ ("date", build c e) ] in
  let parts =
    match c.arg with
    | Array [ e ] -> date e
    | Array l -> refuse 40536 "%s accepts exactly one argument if given an array, but was given %d" c.op (List.length l)
    | Document ((name, _) :: _) when String.starts_with ~prefix:"$" name -> date c.arg
    | Document _ -> named c ~not_object:40539 ~unknown:40535 [ "date"; "timezone" ]
    | e -> date e
  in
  let date = need c 40539 "date" parts and zone = zone c parts in
  computed c parts (fun env -> let ms = moment 16006 c.op (given (value env date)) in read (zone env) ms)

let part_of_time read = part_of_date (fun zone ms -> int (read (Calendar.parts zone ms)))

let to_parts c =
  let parts = named c ~needed:[ (40522, "date") ] ~not_object:40524 ~unknown:40520 [ "date"; "timezone"; "iso8601" ] in
  let date = get "date" parts and zone = zone c parts in
  unless_null parts "timezone" @@ fun () ->
  let iso env =
    match part "iso8601" parts with
    | None -> false
    | Some t -> ( match given (value env t) with Bool b -> b | v -> needs 40521 c.op "a bool as 'iso8601'" v)
  in
  computed c parts (fun env ->
      let date = value env date in
      let zone = zone env in
      let iso = iso env in
      let ms = moment 16006 c.op (given date) in
      let p = Calendar.parts zone ms in
      let day =
        if iso then
          let week, year = Calendar.iso_week zone ms in
          [ ("isoWeekYear", int year); ("isoWeek", int week); ("isoDayOfWeek", int (Calendar.iso_day_of_week zone ms)) ]
        else [ ("year", int p.year); ("month", int p.month); ("day", int p.day) ]
      in
      Document (day @ [ ("hour", int p.hour); ("minute", int p.minute); ("second", int p.second); ("millisecond", int p.millisecond) ]))

let from_parts c =
  let natural = [ "year"; "month"; "day" ] and iso = [ "isoWeekYear"; "isoWeek"; "isoDayOfWeek" ] in
  let names = natural @ [ "hour"; "minute"; "second"; "millisecond" ] @ iso @ [ "timezone" ] in
  let written = unread c ~not_object:40519 ~unknown:40518 names in
  let has name = List.mem_assoc name written in
  let is_iso = not (has "year") in
  if is_iso && not (has "isoWeekYear") then refuse 40516 "%s needs 'year' or 'isoWeekYear'" c.op;
  if List.exists has (if is_iso then natural else iso) then refuse (if is_iso then 40525 else 40489) "%s mixes days of a month with days of a week" c.op;
  let year, month, day = if is_iso then ("isoWeekYear", "isoWeek", "isoDayOfWeek") else ("year", "month", "day") in
  let parts = List.map (fun (name, e) -> (name, build c e)) written in
  let zone = zone c parts in
  unless_null parts "timezone" @@ fun () ->
  let read ?(default = 1) name number =
    let t = part_or (Int default) name parts in
    prepared [ t ] (fun env -> number name (given (value env t)))
  in
  let whole name v = match Num.to_int64 v with Some n -> n | None -> needs 40515 name "a whole number" v in
  let small name v = match whole name v with n when n >= -32768L && n <= 32767L -> Int64.to_int n | _ -> needs 31034 name "a number of 16 bits" v in
  (* MongoDB counts microseconds here *)
  let limited n = if n > 9_223_372_036_854_775L || n < -9_223_372_036_854_775L then refuse 159 "%s gives a date that is out of range" c.op else n in
  let year' = read year whole and month = read month small and day = read day small in
  let hour = read ~default:0 "hour" small and minute = read ~default:0 "minute" small in
  let second = read ~default:0 "second" whole and millisecond = read ~default:0 "millisecond" whole in
  computed c parts (fun env ->
      let hour = hour env in
      let minute = minute env in
      let second = second env in
      let millisecond = millisecond env in
      let zone = zone env in
      let y = year' env in
      let month = month env in
      let day = day env in
      if y < 1L || y > 9999L then needs (if is_iso then 31095 else 40523) year "a number from 1 to 9999" (Int64 y);
      let days = (if is_iso then Calendar.days_of_iso else Calendar.days_of) (Int64.to_int y) month day in
      (* the minutes of a year after 6053 do not fit into the 32 bits of an int in JavaScript *)
      let minutes = Int64.add (Int64.mul (Int64.of_int ((days * 24) + hour)) 60L) (Int64.of_int minute) in
      let seconds = limited (Int64.add (Int64.mul minutes 60L) second) in
      Date (Calendar.global ~from:0L zone (Int64.add (Int64.mul seconds 1000L) (limited millisecond))))

(* ---- dates and text -------------------------------------------------------------------------- *)

(* for those in which something else is said for a null: [None] is one *)
let option read env = match read env with v -> Some v | exception Exit -> None

(* A format is not read beforehand, but not for each date again if it is constant. *)
let reading_format t code op read = option (prepared [ t ] (fun env -> read (text code op "a string as 'format'" (given (value env t)))))

let to_string c =
  let parts = named c ~needed:[ (18628, "date") ] ~not_object:18629 ~unknown:18534 [ "date"; "format"; "timezone"; "onNull" ] in
  let date = get "date" parts and zone = option (zone c parts) and on_null = part_or Null "onNull" parts in
  let format =
    match part "format" parts with
    | Some t -> reading_format t 18533 c.op Date_text.format
    | None ->
      let local = Date_text.format "%Y-%m-%dT%H:%M:%S.%L" in
      fun _ -> Some (fun zone ms -> if zone == Calendar.utc then Date_text.iso ms else local zone ms)
  in
  combine c (List.map snd parts) (fun env ->
      let date = value env date in
      let format = format env in
      match (date, format, zone env) with
      | v, _, _ when nothing v -> value env on_null
      | v, Some format, Some zone -> str (format zone (moment 16006 c.op v))
      | _ -> Null)

let from_string c =
  let names = [ "dateString"; "timezone"; "format"; "onNull"; "onError" ] in
  let parts = named c ~needed:[ (40542, "dateString") ] ~not_object:40540 ~unknown:40541 names in
  let source = get "dateString" parts and zone = option (zone c parts) and on_null = part_or Null "onNull" parts in
  let read =
    match part "format" parts with
    | Some t -> reading_format t 40684 c.op Date_text.read_format
    | None -> fun _ -> Some Date_text.read
  in
  let failed env v = match part "onError" parts with Some t -> value env t | None -> refuse 241 "this is no date: %s" (Bson.brief v) in
  combine c (List.map snd parts) (fun env ->
      let source = value env source in
      let read = read env in
      match (source, read, zone env) with
      | v, _, _ when nothing v -> value env on_null
      | (String s as v), Some read, Some zone -> ( match read zone s with Some ms -> Date ms | None -> failed env v)
      | String _, _, _ -> Null
      | v, _, _ -> failed env v)

(* ---- arithmetic -------------------------------------------------------------------------------- *)

let add c =
  let parts = named c ~not_object:5166400 ~unknown:5166401 [ "startDate"; "unit"; "amount"; "timezone" ] in
  let need name = need c 5166402 name parts in
  let start = need "startDate" and amount = need "amount" in
  let unit = unit c parts (need "unit") in
  unless_null parts "unit" @@ fun () ->
  let zone = zone c parts in
  unless_null parts "timezone" @@ fun () ->
  computed c parts (fun env ->
      let start = given (value env start) in
      let unit = unit env in
      let amount = given (value env amount) in
      let zone = zone env in
      let ms = moment 5166403 c.op start in
      let wrong code = needs code c.op "a whole number as 'amount'" amount in
      match Num.to_int64 amount with
      | None -> wrong 5166405
      | Some n when c.op = "$dateAdd" -> Date (Calendar.add zone unit n ms)
      | Some n -> if n = Int64.min_int then wrong 6045000 else Date (Calendar.add zone unit (Int64.neg n) ms))

let diff c =
  let needed = [ (5166303, "startDate"); (5166304, "endDate"); (5166305, "unit") ] in
  let parts = named c ~needed ~not_object:5166301 ~unknown:5166302 [ "startDate"; "endDate"; "unit"; "timezone"; "startOfWeek" ] in
  let start = get "startDate" parts and until = get "endDate" parts and unit = unit c parts (get "unit" parts) in
  unless_null parts "unit" @@ fun () ->
  let week_start = week_start c parts in
  unless_null parts "startOfWeek" @@ fun () ->
  let zone = zone c parts in
  unless_null parts "timezone" @@ fun () ->
  computed c parts (fun env ->
      let start = given (value env start) and until = given (value env until) in
      let unit = unit env in
      let week_start = week_start env unit in
      let zone = zone env in
      let start = moment 5166307 c.op start in
      Int64 (Calendar.diff zone unit ~week_start start (moment 5166307 c.op until)))

let trunc c =
  let names = [ "date"; "unit"; "binSize"; "timezone"; "startOfWeek" ] in
  let parts = named c ~needed:[ (5439009, "date"); (5439010, "unit") ] ~not_object:5439007 ~unknown:5439008 names in
  let given_date = get "date" parts and unit = unit c parts (get "unit" parts) in
  unless_null parts "unit" @@ fun () ->
  let week_start = week_start c parts in
  unless_null parts "startOfWeek" @@ fun () ->
  let zone = zone c parts in
  unless_null parts "timezone" @@ fun () ->
  let size v =
    let wrong code = needs code c.op "a positive whole number as 'binSize'" v in
    match Num.to_int64 v with None -> wrong 5439017 | Some n -> if n > 0L then n else wrong 5439018
  in
  let bin = match part "binSize" parts with None -> fun _ -> 1L | Some t -> reading c parts t size in
  unless_null parts "binSize" @@ fun () ->
  (* What does not depend on the date is worked out once. If the bin is too large, that is said of the first date. *)
  let trunc env =
    let bin = bin env in
    let unit = unit env in
    let week_start = week_start env unit in
    let zone = zone env in
    match Calendar.trunc zone unit ~bin ~week_start with trunc -> trunc | exception (Refused _ as e) -> fun _ -> raise e
  in
  let trunc = if constants parts then trunc else once c (List.map snd (List.remove_assoc "date" parts)) trunc in
  computed c parts (fun env -> let v = given (value env given_date) in let trunc = trunc env in Date (trunc (moment 5166307 c.op v)))

let count code read =
  unary_or_null (fun op v ->
      match v with Timestamp { t; i } -> Int64 (unsigned (read t i)) | v -> needs code op "a timestamp" v)

let find : string -> (call -> t) option = function
  | "$year" -> Some (part_of_time (fun p -> p.year))
  | "$month" -> Some (part_of_time (fun p -> p.month))
  | "$dayOfMonth" -> Some (part_of_time (fun p -> p.day))
  | "$hour" -> Some (part_of_time (fun p -> p.hour))
  | "$minute" -> Some (part_of_time (fun p -> p.minute))
  | "$second" -> Some (part_of_time (fun p -> p.second))
  | "$millisecond" -> Some (part_of_time (fun p -> p.millisecond))
  | "$dayOfWeek" -> Some (part_of_date (fun zone ms -> int (Calendar.day_of_week zone ms)))
  | "$dayOfYear" -> Some (part_of_date (fun zone ms -> int (Calendar.day_of_year zone ms)))
  | "$week" -> Some (part_of_date (fun zone ms -> int (Calendar.week zone ms)))
  | "$isoWeek" -> Some (part_of_date (fun zone ms -> int (fst (Calendar.iso_week zone ms))))
  | "$isoWeekYear" -> Some (part_of_date (fun zone ms -> Int64 (Int64.of_int (snd (Calendar.iso_week zone ms)))))
  | "$isoDayOfWeek" -> Some (part_of_date (fun zone ms -> int (Calendar.iso_day_of_week zone ms)))
  | "$dateToParts" -> Some to_parts
  | "$dateFromParts" -> Some from_parts
  | "$dateToString" -> Some to_string
  | "$dateFromString" -> Some from_string
  | "$dateAdd" | "$dateSubtract" -> Some add
  | "$dateDiff" -> Some diff
  | "$dateTrunc" -> Some trunc
  | "$tsSecond" -> Some (count 5687301 (fun t _ -> t))
  | "$tsIncrement" -> Some (count 5687302 (fun _ i -> i))
  | _ -> None
