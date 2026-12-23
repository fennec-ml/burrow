open Refused

let months = [| "January"; "February"; "March"; "April"; "May"; "June"; "July"; "August"; "September"; "October"; "November"; "December" |]
let weekdays = [| "Sunday"; "Monday"; "Tuesday"; "Wednesday"; "Thursday"; "Friday"; "Saturday" |]

(* a name, or its first three letters *)
let index_of names word =
  let word = String.lowercase_ascii word in
  let rec go i =
    if i = Array.length names then None
    else
      let name = String.lowercase_ascii names.(i) in
      if word = name || word = String.sub name 0 3 then Some i else go (i + 1)
  in
  go 0

let weekday = index_of weekdays

(* ---- formats ------------------------------------------------------------------------------- *)

let check known format =
  let rec go from =
    match String.index_from_opt format from '%' with
    | None -> ()
    | Some i when i + 1 = String.length format -> refuse 18535 "a format ends with '%%'"
    | Some i when String.contains known format.[i + 1] -> go (i + 2)
    | Some i -> refuse 18536 "there is no '%%%c' in a format" format.[i + 1]
  in
  go 0

let each format ~text ~field =
  let rec go i =
    if i < String.length format then
      if format.[i] = '%' then begin field format.[i + 1]; go (i + 2) end
      else begin text format.[i]; go (i + 1) end
  in
  go 0

(* ---- writing --------------------------------------------------------------------------------- *)

let rec padded b width n =
  if width > 0 then begin
    padded b (width - 1) (n / 10);
    Buffer.add_char b (Char.chr (48 + (n mod 10)))
  end

let four_digits year = if year < 0 || year > 9999 then refuse 18537 "the year %d has more than four digits" year else year

(* By itself, for most programs need no other form, and the formats weigh much more than this. *)
let iso ms =
  let p = Calendar.parts Calendar.utc ms and b = Buffer.create 24 in
  let part width n after = padded b width n; Buffer.add_char b after in
  part 4 (four_digits p.year) '-';
  part 2 p.month '-';
  part 2 p.day 'T';
  part 2 p.hour ':';
  part 2 p.minute ':';
  part 2 p.second '.';
  part 3 p.millisecond 'Z';
  Buffer.contents b

let format spec =
  check "YmdHMSLjwuUVGbBzZ%" spec;
  fun zone ms ->
    let p = Calendar.parts zone ms and b = Buffer.create 24 in
    let padded = padded b in
    let year y = padded 4 (four_digits y) in
    (* MongoDB looks at the whole second, which before 1970 is the next one *)
    let ahead () = zone.Calendar.ahead (Int64.mul (Int64.div ms 1000L) 1000L) / 60_000 in
    let field = function
      | 'Y' -> year p.year
      | 'm' -> padded 2 p.month
      | 'd' -> padded 2 p.day
      | 'H' -> padded 2 p.hour
      | 'M' -> padded 2 p.minute
      | 'S' -> padded 2 p.second
      | 'L' -> padded 3 p.millisecond
      | 'j' -> padded 3 (Calendar.day_of_year zone ms)
      | 'w' -> padded 1 (Calendar.day_of_week zone ms)
      | 'u' -> padded 1 (Calendar.iso_day_of_week zone ms)
      | 'U' -> padded 2 (Calendar.week zone ms)
      | 'V' -> padded 2 (fst (Calendar.iso_week zone ms))
      | 'G' -> year (snd (Calendar.iso_week zone ms))
      | 'b' -> Buffer.add_substring b months.(p.month - 1) 0 3
      | 'B' -> Buffer.add_string b months.(p.month - 1)
      | 'Z' -> Buffer.add_string b (string_of_int (ahead ()))
      | 'z' ->
        let minutes = ahead () in
        Printf.bprintf b "%c%04d" (if minutes < 0 then '-' else '+') ((abs minutes / 60 * 100) + (abs minutes mod 60))
      | c -> Buffer.add_char b c
    in
    each spec ~text:(Buffer.add_char b) ~field;
    Buffer.contents b

(* ---- reading ----------------------------------------------------------------------------------- *)

exception Unlike

(* What a text tells has its place in an array, where [untold] is what it does not. *)
let untold = min_int
let year = 0 and month = 1 and day = 2 and iso_year = 3 and iso_week = 4 and iso_day = 5
let hour = 6 and minute = 7 and second = 8 and microsecond = 9 and offset = 10 and day_of_week = 11 and weeks = 12

type reader = { text : string; mutable at : int; told : int array }

let peek r = if r.at < String.length r.text then r.text.[r.at] else '\000'
let accept r chars = r.at < String.length r.text && Text.has chars r.text.[r.at] && (r.at <- r.at + 1; true)
let rec skip r chars = if accept r chars then skip r chars
let expect r chars = if not (accept r chars) then raise_notrace Unlike

(* also the two that break no line, which JavaScript writes before AM and PM *)
let rec blanks r =
  let is_here s = Text.is_at r.text s r.at in
  let size = if is_here " " || is_here "\t" then 1 else if is_here "\u{a0}" then 2 else if is_here "\u{202f}" then 3 else 0 in
  if size > 0 then begin r.at <- r.at + size; blanks r end

(* so many digits, as long as they make no more than [top] *)
let number ?(least = 1) ?(top = max_int) most r =
  let from = r.at in
  let rec go n =
    match peek r with
    | '0' .. '9' as c when r.at - from < most && (10 * n) + Char.code c - 48 <= top -> r.at <- r.at + 1; go ((10 * n) + Char.code c - 48)
    | _ -> n
  in
  let n = go 0 in
  if r.at - from < least then raise_notrace Unlike else n

(* [5] is 500000 microseconds *)
let fraction most r =
  let from = r.at in
  let n = number most r in
  let rec shift n digits = if digits = 6 then n else shift (10 * n) (digits + 1) in
  shift n (r.at - from)

let within least top n = if n < least || n > top then raise_notrace Unlike else n
let is_end r = r.at = String.length r.text

let read_iso text =
  let r = { text; at = 0; told = [||] } in
  let two least top = within least top (number ~least:2 2 r) in
  let ahead () =
    if is_end r || accept r "Z" then 0
    else begin
      let sign = if accept r "-" then -1 else (expect r "+"; 1) in
      let hours = two 0 23 in
      sign * ((60 * hours) + if accept r ":" || not (is_end r) then two 0 59 else 0)
    end
  in
  let time (day : Calendar.parts) =
    expect r "T";
    let hour = two 0 23 in
    expect r ":";
    let minute = two 0 59 in
    let second = if accept r ":" then two 0 59 else 0 in
    let millisecond = if accept r "." then fraction 6 r / 1000 else 0 in
    skip r "0123456789";
    { day with hour; minute = minute - ahead (); second; millisecond }
  in
  try
    let year = number ~least:4 4 r in
    expect r "-";
    let month = two 1 12 in
    expect r "-";
    let day = two 1 31 in
    if Calendar.(civil (days_of year month day)) <> (year, month, day) then raise_notrace Unlike;
    let day : Calendar.parts = { year; month; day; hour = 0; minute = 0; second = 0; millisecond = 0 } in
    let parts = if is_end r then day else time day in
    if is_end r then Some (Calendar.of_parts Calendar.utc parts) else None
  with Unlike -> None

let word r =
  let from = r.at in
  while (match peek r with 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false) do r.at <- r.at + 1 done;
  String.sub r.text from (r.at - from)

let some = function Some n -> n | None -> raise_notrace Unlike
let short = Array.map (fun name -> String.sub name 0 3) months
let roman = [ "I"; "II"; "III"; "IV"; "V"; "VI"; "VII"; "VIII"; "IX"; "X"; "XI"; "XII" ]
let month_in names word = if String.lowercase_ascii word = "sept" then Some 8 else index_of names word

let month_name r =
  let word = word r in
  1 + some (match month_in months word with None -> List.find_index (String.equal word) roman | found -> found)

(* The names that clocks had since 1970 for so many seconds, as MongoDB knows them: Korea was half an hour behind once. *)
let zones =
  [ (0, "utc gmt wet uct"); (3600, "cet bst met west wat"); (7200, "cest eet mest cat sast ist wast"); (10800, "msk eest idt eat");
    (14400, "msd"); (18000, "pkt"); (21600, "pkst"); (25200, "wib"); (28800, "hkt awst wita"); (30600, "kst"); (32400, "jst wit hkst awdt");
    (34200, "acst"); (36000, "aest chst gst kdt jdt"); (37800, "acdt"); (39600, "aedt"); (43200, "nzst"); (46800, "nzdt"); (-9052, "ndt");
    (-10800, "adt"); (-12600, "nst"); (-14400, "ast edt"); (-18000, "est cdt"); (-21600, "cst mdt"); (-25200, "mst pdt"); (-28800, "pst akdt");
    (-32400, "akst"); (-34200, "hdt"); (-36000, "hst"); (-39600, "sst") ]

(* also the letters of the hours, of which [J] is none *)
let named_offset word =
  let word = String.lowercase_ascii word in
  if String.length word = 1 then 3600 * (some (String.index_opt "yxwvutsrqponzabcdefghiklm" word.[0]) - 12)
  else fst (some (List.find_opt (fun (_, names) -> List.mem word (String.split_on_char ' ' names)) zones))

(* [2], [02], [0200], [02:00], [02:00:30]: which digits are the hours depends on how many characters there are *)
let seconds s =
  let from i =
    let rec go n i = if i < String.length s && s.[i] <> ':' then go ((10 * n) + Char.code s.[i] - 48) (i + 1) else n in
    go 0 i
  in
  let clock hours minutes seconds = (3600 * hours) + (60 * minutes) + seconds in
  let colon i = i < String.length s && s.[i] = ':' in
  match String.length s with
  | 1 | 2 -> clock (from 0) 0 0
  | 3 | 4 when colon 1 -> clock (from 0) (from 2) 0
  | 3 | 4 | 5 when colon 2 -> clock (from 0) (from 3) 0
  | 3 | 4 -> clock (from 0 / 100) (from 0 mod 100) 0
  | 6 -> clock (from 0 / 10000) (from 0 / 100 mod 100) (from 0 mod 100)
  | 8 when colon 2 && colon 5 -> clock (from 0) (from 3) (from 6)
  | _ -> raise_notrace Unlike

(* Among other things it has to look like a time, for it ends where that does. *)
let signed_offset ~alone r =
  let sign = if accept r "+" then 1 else begin expect r "-"; -1 end in
  let from = r.at in
  if alone then skip r "0123456789:"
  else begin
    ignore (number ~top:24 2 r);
    let colon = accept r ":" in
    ignore (number ~least:(if colon then 1 else 0) ~top:59 2 r);
    if r.at - from = (if colon then 5 else 4) && (if colon then accept r ":" else peek r >= '0' && peek r <= '9') then ignore (number ~least:2 ~top:60 2 r)
  end;
  sign * seconds (String.sub r.text from (r.at - from))

let result told zone =
  let is part = told.(part) <> untold in
  let get part default = if is part then told.(part) else default in
  let natural = is year || is month || is day and iso = is iso_year || is iso_week || is iso_day in
  let days =
    if iso && is iso_year && not natural then Calendar.days_of_iso told.(iso_year) (get iso_week 1) (get iso_day 1)
    else if iso || not (is year && is month && is day) then raise_notrace Unlike
    else
      let from = Calendar.days_of told.(year) told.(month) 1 and until = Calendar.days_of told.(year) (told.(month) + 1) 1 in
      if told.(month) < 1 || told.(month) > 12 || told.(day) < 1 || told.(day) > until - from then raise_notrace Unlike;
      from + told.(day) - 1
  in
  (* a day of the week that is not that of the date is the next one *)
  let days = if is day_of_week then days + ((told.(day_of_week) - Calendar.weekday days + 7) mod 7) + (7 * get weeks 0) else days in
  let hour = get hour 0 and minute = get minute 0 and second = get second 0 in
  if hour > 23 || minute > 59 || second > 59 then raise_notrace Unlike;
  let time = (((hour * 60) + minute) * 60) + second in
  let local = Int64.add (Int64.mul (Int64.of_int days) 86_400_000L) (Int64.of_int (1000 * time)) in
  let ms =
    if not (is offset) then Calendar.global ~from:0L zone local
    else if zone != Calendar.utc then raise_notrace Unlike
    else Int64.sub local (Int64.mul (Int64.of_int told.(offset)) 1000L)
  in
  (* what is finer than a millisecond is dropped towards 1970 *)
  let fine = get microsecond 0 in
  let ms = Int64.add ms (Int64.of_int (if fine < 0 then ((fine + 1) / 1000) - 1 else fine / 1000)) in
  let ms = if ms < 0L && fine mod 1000 <> 0 then Int64.succ ms else ms in
  if Int64.abs ms > 9_223_372_036_854_775L then refuse 159 "the date is out of range";
  ms

let reading f zone text =
  let r = { text; at = 0; told = Array.make 13 untold } in
  match f r; if r.at < String.length text then raise_notrace Unlike; result r.told zone with ms -> Some ms | exception Unlike -> None

let read_format spec =
  check "YmdHMSLjuVGbBzZ%" spec;
  let field r c =
    let tell part n = r.told.(part) <- n in
    match c with
    | 'Y' -> tell year (number 4 r)
    | 'm' -> tell month (number 2 r)
    | 'd' -> tell day (number 2 r)
    | 'b' | 'B' -> tell month (month_name r)
    | 'j' ->
      (* MongoDB counts them from 0 here *)
      if r.told.(year) = untold then raise_notrace Unlike;
      let y, m, d = Calendar.civil (Calendar.days_of r.told.(year) 1 1 + number 3 r) in
      tell year y; tell month m; tell day d
    | 'G' -> tell iso_year (number 4 r)
    | 'V' -> tell iso_week (within 1 53 (number 2 r))
    | 'u' -> tell iso_day (within 1 7 (number 1 r))
    | 'H' -> tell hour (number 2 r)
    | 'M' -> tell minute (number ~least:2 2 r)
    | 'S' -> tell second (number ~least:2 2 r)
    | 'L' -> tell microsecond (fraction 3 r)
    | 'z' ->
      skip r " \t(";
      let name = word r in
      tell offset (match (name, peek r) with ("" | "GMT"), ('+' | '-') -> signed_offset ~alone:true r | _ -> named_offset name);
      skip r ")"
    | 'Z' ->
      let sign = if accept r "+" then 60 else begin expect r "-"; -60 end in
      tell offset (sign * number ~least:0 15 r)
    | c -> expect r (String.make 1 c)
  in
  reading (fun r -> each spec ~text:(fun c -> expect r (String.make 1 c)) ~field:(field r))

(* ---- without a format ------------------------------------------------------------------------------- *)

(* How the parts of a text may look. Of those that fit, the longest is meant, and of these the first. See [part] for the letters. *)
let shapes =
  [ (* times *)
    "?h:i"; "?h:i:s"; "?h:i:s.f"; "?HIS"; "th"; "g a"; "g:I a"; "g:i:S a"; "g;I;S:fa"; "4?HI";
    (* dates *)
    "Y-m-d"; "Y-m1"; "y-m-d"; "Y/m/d"; "Y/M/D/"; "YMD"; "e-M-D"; "m/d/y"; "m/d"; "d.m.Y"; "d.m.2"; "d-m-Y"; "Yj"; "Y-j"; "Y.j";
    "dn~b~y"; "dn~b"; "b~d,y"; "b~d,"; "b~Y1"; "Y~b1"; "y-B-D"; "B-D-y";
    "G-WV"; "G-WV-u"; "G-WVu"; "GWV"; "GWVu"; "GWV-u";
    "w"; "#"; "Y"; "z"; "(Z)";
    (* both, some of which end where the date and the time alone would go on *)
    "Y-m-dTh:i:s"; "Y-M-DTH:I:S.f"; "YMDTh:I:S"; "b~d,h:i"; "b~d,h:i:s"; "b~d,g:I a"; "b~d,g:i:S a"; "Y;M;D H;I;S"; "d/B/Y;H;I;S z" ]

let part tell r = function
  | 'Y' -> tell year (number ~least:4 4 r)
  | 'y' ->
    let from = r.at in
    let n = number 4 r in
    tell year (if r.at - from = 4 || n > 99 then n else if n < 70 then 2000 + n else 1900 + n)
  | '2' -> let n = number ~least:2 2 r in tell year (if n < 70 then 2000 + n else 1900 + n)
  | 'e' ->
    let sign = if accept r "+" then 1 else begin expect r "-"; -1 end in
    tell year (sign * number ~least:4 6 r)
  | 'm' -> tell month (number ~top:12 2 r)
  | 'M' -> tell month (number ~least:2 ~top:12 2 r)
  | 'b' -> tell month (month_name r)
  | 'B' -> tell month (1 + some (month_in short (word r)))
  | 'd' -> tell day (number ~top:31 2 r)
  | 'D' -> tell day (number ~least:2 ~top:31 2 r)
  | '1' -> tell day 1
  (* MongoDB reads the day of a year but knows only those of January *)
  | 'j' -> tell month 1; tell day (number ~least:3 ~top:366 3 r)
  | 'G' -> tell iso_year (number ~least:4 4 r)
  | 'V' -> tell iso_week (within 1 53 (number ~least:2 ~top:53 2 r))
  | 'u' -> tell iso_day (number ~top:7 1 r)
  | 'h' -> tell hour (number ~top:24 2 r)
  | 'H' -> tell hour (number ~least:2 ~top:24 2 r)
  | 'g' -> tell hour (within 1 12 (number ~top:12 2 r))
  | 'i' -> tell minute (number ~top:59 2 r)
  | 'I' -> tell minute (number ~least:2 ~top:59 2 r)
  | 's' -> tell second (number ~top:59 2 r)
  | 'S' -> tell second (number ~least:2 ~top:59 2 r)
  | 'f' -> tell microsecond (fraction 6 r); skip r "0123456789"
  | 'a' ->
    let noon = if accept r "pP" then 12 else begin expect r "aA"; 0 end in
    ignore (accept r "."); expect r "mM"; ignore (accept r ".");
    if r.at < String.length r.text then expect r " \t\000";
    let shown = r.told.(hour) in
    tell hour untold; tell hour ((shown mod 12) + noon)
  (* Four digits are a year if there is a time already. If not they are one, but MongoDB makes it ten seconds less, unless a day of
     the week stands before it. *)
  | '4' -> if r.told.(hour) <> untold then raise_notrace Unlike else if r.told.(day_of_week) = untold then tell microsecond (-9_999_999)
  (* what was said about the time before is forgotten *)
  | 'w' -> tell day_of_week (some (weekday (word r))); List.iter (fun part -> tell part untold) [ hour; minute; second; microsecond ]
  (* [2 Sun] is the second Sunday from the date on *)
  | '#' ->
    let rec signed n = if accept r "+" then signed n else if accept r "-" then signed (-n) else begin skip r " \t"; n * number 8 r end in
    let n = signed 1 in
    blanks r;
    tell weeks (if n > 0 then n - 1 else n); tell day_of_week (some (weekday (word r)))
  | 'z' ->
    if Text.is_at r.text "GMT" r.at then r.at <- r.at + 3;
    tell offset (signed_offset ~alone:false r)
  | 'Z' -> tell offset (named_offset (word r))
  | ' ' -> blanks r
  | '~' -> skip r " \t.-"
  (* a day ends with the text or with some of these, among which are the letters of 1st, 2nd, 3rd and 4th *)
  | ',' -> if r.at < String.length r.text then begin expect r ",.stndrh \t"; skip r ",.stndrh \t" end
  | 'n' -> (
    match String.sub r.text r.at 2 with
    | "st" | "nd" | "rd" | "th" -> r.at <- r.at + 2
    | _ | (exception Invalid_argument _) -> ())
  | '?' -> ignore (accept r "tT")
  | 't' -> expect r "tT"
  | ':' -> expect r ":."
  | ';' -> expect r ":"
  | ('(' | ')') as c -> ignore (accept r (String.make 1 c))
  | c -> expect r (String.make 1 c)

(* What programs write is read without looking at all the shapes. *)
let as_programs_write =
  reading (fun r ->
      let shape = String.iter (part (fun part n -> r.told.(part) <- n) r) in
      shape "Y-M-D";
      if r.at < String.length r.text then begin
        shape "TH:I:S";
        if peek r = '.' then shape ".f";
        if peek r = 'Z' then shape "Z" else if r.at < String.length r.text then shape "z"
      end)

let in_any_shape zone text =
  let read r =
    (* only a year and a day of the week may be told again *)
    let tell part n =
      if n <> untold && r.told.(part) <> untold && part <> year && part <> day_of_week then raise_notrace Unlike;
      r.told.(part) <- n
    in
    let rec between () = let from = r.at in blanks r; skip r ",.\n\000"; if r.at > from then between () in
    let rec go () =
      between ();
      let from = r.at in
      if from < String.length r.text then begin
        let best = ref "" and until = ref from in
        let attempt shape =
          r.at <- from;
          match String.iter (part (fun _ _ -> ()) r) shape with
          | () -> if r.at > !until then begin best := shape; until := r.at end
          | exception Unlike -> ()
        in
        List.iter attempt shapes;
        if !best = "" then raise_notrace Unlike;
        r.at <- from;
        String.iter (part tell r) !best;
        go ()
      end
    in
    go ()
  in
  reading read zone (String.trim text)

let read zone text = match as_programs_write zone text with None -> in_any_shape zone text | found -> found
