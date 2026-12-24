(* What clocks show, above all around the times at which they are changed: parts of dates, texts, where units of time begin, and how many there are
   between two dates. C has what OCaml has. *)
open Support
open Test_formulas

(* In some the clocks are changed at midnight, or by half an hour, or it is winter that is not usual. In one there has been a day less. *)
let zones =
  Random_expressions.those_known
    [ "UTC"; "GMT"; "+05:45"; "-0330"; "Europe/Berlin"; "Europe/Dublin"; "America/New_York"; "America/Havana"; "America/Sao_Paulo"; "America/St_Johns";
      "Australia/Lord_Howe"; "Asia/Kolkata"; "Pacific/Apia"; "Africa/Casablanca"; "Asia/Gaza"; "Asia/Manila" ]

let hour = 3_600_000L
let day = Int64.mul 24L hour
let on year month day_ = Int64.mul (Int64.of_int (Query.Calendar.days_of year month day_)) day
let from = on 1890 1 1
let until = on 2099 12 30

(* the first milliseconds at which they show something else *)
let changes_of (zone : Query.Calendar.zone) =
  let rec first a b =
    if Int64.sub b a <= 1L then b else let m = Int64.div (Int64.add a b) 2L in if zone.ahead m = zone.ahead a then first m b else first a m
  in
  let rec go all at =
    if at > until then all else
      let next = Int64.add at day in
      go (if zone.ahead next = zone.ahead at then all else first at next :: all) next
  in
  go [] from

(* where clocks go back by an hour, the first two of these show the same one after the other, but not how far they are ahead *)
let some_dates zone =
  let near at =
    let some = [ Random.int64 hour; Int64.neg (Random.int64 day); Random.int64 (Int64.mul 40L day) ] in
    List.map (Int64.add at) ([ 0L; Int64.neg hour; -1L; -500L; 999L; -1000L; Int64.neg day ] @ some)
  in
  let some = List.filter (fun _ -> Random.int 4 = 0) (changes_of zone) in
  List.concat_map near some @ List.init 200 (fun _ -> Int64.add from (Random.int64 (Int64.sub until from)))

(* ---- what is asked of [$at], and of [$to] ---- *)

let s = Bson.str
let at = s "$at"
let zoned op zone parts = d [ (op, d (parts @ [ ("timezone", s zone) ])) ]

let starts zone =
  List.concat_map
    (fun unit ->
      let of_ parts = zoned "$dateTrunc" zone ([ ("date", at); ("unit", s unit) ] @ parts) in
      let weeks = if unit = "week" then List.map (fun day -> of_ [ ("startOfWeek", s day) ]) [ "mon"; "Saturday" ] else [] in
      of_ [] :: of_ [ ("binSize", Bson.Int (2 + Random.int 40)) ] :: of_ [ ("binSize", Bson.Int (2 + Random.int 1999)) ] :: weeks)
    Random_expressions.units

let between zone =
  let of_ unit parts = zoned "$dateDiff" zone ([ ("startDate", at); ("endDate", s "$to"); ("unit", s unit) ] @ parts) in
  of_ "week" [ ("startOfWeek", s "tuesday") ] :: List.map (fun unit -> of_ unit []) Random_expressions.units

let texts zone = List.map (fun format -> zoned "$dateToString" zone [ ("date", at); ("format", s format); ("onNull", s "never") ])

let all_of zone =
  let parts = List.map (fun op -> zoned op zone [ ("date", at) ]) Random_expressions.parts_of_date in
  let texts = zoned "$dateToString" zone [ ("date", at) ] :: texts zone [ "%Y-%m-%d"; "%d. %B %G, %V"; "%b%%%j-%w%u%U"; "%Y-%m-%d %H h"; "%H:%M"; "%S"; "" ] in
  parts @ starts zone @ between zone @ texts

(* How far clocks are ahead is asked for a whole second, and before 1970 C leaves it at that. *)
let how_far zone = texts zone [ "%Y-%m-%dT%H:%M:%S.%L%z"; "%Z %H" ]

let said c = Printf.sprintf "%d values, of which C does not know %d, and %d fail" c.values c.odd c.failed

let%test_unit "around the changes of clocks" =
  Random.init 37;
  let counts = counted () and others = counted () in
  with_table (fun txn table ->
      List.iter
        (fun name ->
          let dates = some_dates (Query.Calendar.zone name) in
          let other ms = if Random.bool () then Random_bson.pick dates else Int64.add ms (Random.int64 (Int64.mul 3L day)) in
          let docs = List.map (fun ms -> d (List.sort compare [ ("at", Bson.Date ms); ("to", Date (other ms)) ])) dates in
          let same docs = same_values counts table txn (all_of name) docs; same_values others table txn (how_far name) docs in
          same docs;
          (* one after the other, as they mostly come *)
          same (List.sort Bson.compare docs))
        zones);
  check (said counts) (counts.values > 100_000 && counts.odd = 0 && counts.failed = 0);
  check (said others) (others.odd < others.values / 2 && others.failed = 0)

(* Dates that are far away, others that are dates as well, and what is none. *)
let%test_unit "all that can be a date" =
  Random.init 41;
  let far = Query.Formula.furthest and least = Int64.add Int64.min_int 86_400_001L and most = Int64.sub Int64.max_int 86_400_001L in
  let years = [ on (-1) 12 31; on 0 1 1; on 0 12 31; on 1 1 1; on 1600 2 29; on 1900 3 1; on 2099 12 31; on 2100 1 1; on 2400 2 29 ] in
  let near ms = List.map (fun by -> Bson.Date (Int64.add ms by)) [ -1L; 0L; 1L; day; Int64.neg day ] in
  let others : Bson.t list =
    [ Null; Timestamp { t = 0; i = 5 }; Timestamp { t = 0x7fffffff; i = 1 }; Timestamp { t = 0xffffffff; i = 1 }; Object_id "65550f0a0102030405060708";
      Object_id "ffffffff0102030405060708"; s "2024-01-01"; Int 5; Int64 5L; Float 5.; Bool true; Binary { subtype = 0; data = "12345678" };
      Bson.array [ Date 0L ]; d [ ("at", Date 0L) ]; Min_key ]
  in
  let all = List.concat_map near ([ 0L; far; Int64.neg far; least; most; on 9999 12 31; on 10_000 1 1 ] @ years) @ others in
  let docs = d [] :: List.map (fun v -> d [ ("at", v); ("to", Random_bson.pick all) ]) all in
  let counts = counted () in
  with_table (fun txn table ->
      List.iter (fun zone -> same_values counts table txn (all_of zone @ how_far zone) docs) ([ "+14:00"; "-1200" ] @ zones));
  check (said counts) (counts.odd < counts.values / 3 && counts.failed > 1000)
