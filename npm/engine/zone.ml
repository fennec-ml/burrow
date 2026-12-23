let day = 86_400_000.

(* "1/2/2026, GMT+01:00", only "GMT" for no difference, and long ago also "GMT+00:53:28" *)
let ahead shown =
  let at = String.index shown 'T' + 1 in
  if at = String.length shown then 0
  else
    let seconds =
      match List.map int_of_string (String.split_on_char ':' (String.sub shown (at + 1) (String.length shown - at - 1))) with
      | [ h; m; s ] -> (((h * 60) + m) * 60) + s
      | [ h; m ] -> ((h * 60) + m) * 60
      | _ -> 0
    in
    1000 * if shown.[at] = '-' then -seconds else seconds

(* Asking is slow. A day has one answer for all of its times, unless the clocks are changed on it. *)
let by_day ask =
  let days = Table.create () in
  fun ms ->
    let ms = Int64.to_float ms in
    let number = Float.floor (ms /. day) in
    let all_day =
      match Table.find_opt days number with
      | Some known -> known
      | None ->
        let first = ask (number *. day) in
        let known = if first = ask ((number *. day) +. day -. 1.) then Some first else None in
        Table.replace days number known;
        known
    in
    match all_day with Some answer -> answer | None -> ask ms

(* JavaScript writes behind a date what it is asked for: the difference to UTC, or how the time that clocks show is called *)
let format name shown = Js.(make (expr "Intl.DateTimeFormat") [| text "en"; obj [| ("timeZone", text name); ("timeZoneName", text shown) |] |])
let written format ms = Js.(to_text (meth format "format" [| float ms |]))

(* It takes "us/eastern" and "Europe/berlin" too, and MongoDB does not. All names begin with a capital letter. *)
let is_spelled_so format name =
  let known = Js.(to_text (get (meth format "resolvedOptions" [||]) (text "timeZone"))) in
  let is_other_case = String.equal (String.lowercase_ascii known) (String.lowercase_ascii name) && not (String.equal known name) in
  name >= "A" && name < "[" && not is_other_case

(* It is called "Central European Summer Time" or "Eastern Daylight Time". Before 1970 nothing has a name, and it is taken for summer
   time when clocks are ahead of those in January or in July. *)
let is_summer format ahead ms =
  let called = written format (Int64.to_float ms) in
  let is like = Js.(to_bool (meth like "test" [| text called |])) in
  let year = (Calendar.parts Calendar.utc ms).year in
  let in_ month = ahead (Int64.mul (Int64.of_int (Calendar.days_of year month 1)) 86_400_000L) in
  is (Js.expr "/Summer|Daylight/") || (is (Js.expr "/GMT/") && ahead ms > Int.min (in_ 1) (in_ 7))

let zones = Table.create ()

let find name =
  match Table.find_opt zones name with
  | Some zone -> zone
  | None ->
    let zone =
      match format name "longOffset" with
      | offset when is_spelled_so offset name ->
        let ahead = by_day (fun ms -> ahead (written offset ms)) in
        Some { Calendar.ahead; is_summer = is_summer (format name "long") ahead }
      | _ | (exception _) -> None
    in
    Table.replace zones name zone;
    zone
