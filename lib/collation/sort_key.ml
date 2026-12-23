open Query

(* The weight that nearly all elements have on a level is not written for each, but as how many are in a row: from [low] on if a smaller
   weight or nothing follows, and from [high] down if a greater one does, so that the longer row is on the right side of the shorter
   one. [middle] stands for as many as one byte can say. *)
type row = { out : Buffer.t; low : int; middle : int; high : int; mutable length : int }

let row out low middle high = { out; low; middle; high; length = 0 }
let one_more row = row.length <- row.length + 1

let finish row ~greater =
  if row.length > 0 then begin
    let most = row.middle - row.low + 1 and n = row.length - 1 in
    for _ = 1 to n / most do Buffer.add_uint8 row.out row.middle done;
    Buffer.add_uint8 row.out (if greater then row.high - (n mod most) else row.low + (n mod most));
    row.length <- 0
  end

(* a weight without the zeros at its end *)
let rec write out ~bits w =
  if w <> 0 then begin
    let rest = bits - 8 in
    Buffer.add_uint8 out (w lsr rest);
    write out ~bits:rest (w land ((1 lsl rest) - 1))
  end

(* that of U+FFFE, which stands between two texts that are sorted one after the other *)
let between = 0x02000000

(* ---- the levels --------------------------------------------------------------- *)

(* a first byte that many letters share is written once for those in a row, and what ends the row says whether it goes up or down *)
let primary out order e =
  let shared = ref 0 in
  for i = 0 to Elements.length e - 1 do
    Pace.at i;
    let own = Elements.primary e i in
    if own <> 0 then begin
      let p = Order.moved order own and compressible = Order.compressible own in
      let first = p lsr 24 in
      if not (compressible && first = !shared) then begin
        if !shared > 0 then if first > !shared then Buffer.add_uint8 out 0xff else if first > 2 then Buffer.add_uint8 out 3;
        Buffer.add_uint8 out first;
        shared := if compressible then first else 0
      end;
      write out ~bits:24 (p land 0xffffff)
    end
  done

(* [n] elements from this one on, or back from it if [step] is -1 *)
let accents out e first step n =
  let row = row out 0x05 0x25 0x45 in
  for i = 0 to n - 1 do
    Pace.at i;
    match Elements.secondary e (first + (i * step)) with
    | 0 -> ()
    | 0x0500 -> one_more row
    | s -> finish row ~greater:(s > 0x0500); write out ~bits:16 s
  done;
  finish row ~greater:false

(* in French the last accent counts first *)
let rec accents_backwards out e from =
  let n = Elements.length e in
  let rec stop i = if i < n && Elements.primary e i <> between then stop (i + 1) else i in
  let until = stop from in
  accents out e (until - 1) (-1) (until - from);
  if until < n then begin Buffer.add_uint8 out 2; accents_backwards out e (until + 1) end

(* Small and capital alone, two to a byte: 1 to 13 and 14 for mixed and 15 for capital letters, or if these are first 3 to 15, 2 and 1 *)
let cases out e ~upper_first ~with_accents =
  let halves = Buffer.create 16 and small = ref 0 in
  let most = if upper_first then 13 else 7 in
  let finish ~greater =
    if !small > 0 && (greater || upper_first || Buffer.length halves > 0) then begin
      let n = !small - 1 in
      for _ = 1 to n / most do Buffer.add_uint8 halves (if upper_first then 3 else 7) done;
      Buffer.add_uint8 halves (if upper_first then 3 + (n mod most) else if greater then 13 - (n mod most) else 1 + (n mod most))
    end;
    small := 0
  in
  for i = 0 to Elements.length e - 1 do
    Pace.at i;
    if if with_accents then Elements.secondary e i <> 0 else Elements.primary e i <> 0 then
      match Elements.tertiary e i lsr 14 with
      | 0 -> incr small
      | case -> finish ~greater:true; Buffer.add_uint8 halves (if upper_first then 3 - case else 13 + case)
  done;
  finish ~greater:false;
  let n = Buffer.length halves in
  let half i = if i < n then Char.code (Buffer.nth halves i) else 0 in
  for i = 0 to ((n + 1) / 2) - 1 do Buffer.add_uint8 out ((half (2 * i) lsl 4) lor half ((2 * i) + 1)) done

(* with small and capital in it, unless they have a level of their own or do not come first *)
let tertiary out e (case_first : Settings.case_first) =
  let row, mask =
    match case_first with
    | Off -> (row out 0x05 0x65 0xc5, 0x3f3f)
    | Lower -> (row out 0x05 0x25 0x45, 0xff3f)
    | Upper -> (row out 0x85 0xa5 0xc5, 0xff3f)
  in
  for i = 0 to Elements.length e - 1 do
    Pace.at i;
    match Elements.tertiary e i land mask with
    | 0 -> ()
    | 0x0500 -> one_more row
    | t ->
      let t =
        match case_first with
        | Off -> if t > 0x0500 then t + 0xc000 else t
        | Lower -> if t > 0x0500 then t + 0x4000 else t
        | Upper when Elements.secondary e i = 0 -> t + 0x4000
        | Upper -> let t = t lxor 0xc000 in if t < 0xc500 then t - 0x4000 else t
      in
      finish row ~greater:(t lsr 8 >= row.low);
      write out ~bits:16 t
  done;
  finish row ~greater:false

let variable e i ~below = let p = Elements.primary e i in p > between && p < below

(* the next one that is a letter of its own, for marks go with what they are on *)
let rec after_marks e i = Pace.at i; if i < Elements.length e && Elements.primary e i = 0 then after_marks e (i + 1) else i

(* what is left if spaces and punctuation do not count before the fourth level *)
let without_variable e ~below =
  let left = Elements.create (Elements.length e) in
  let rec go i =
    if i < Elements.length e then
      if variable e i ~below then go (after_marks e (i + 1))
      else begin Pace.at i; Elements.append left e ~at:i ~count:1; go (i + 1) end
  in
  go 0;
  left

let quaternary out order e ~below =
  let empty = Buffer.length out and row = row out 0x1c 0x8c 0xfc in
  let rec go i =
    if i < Elements.length e then
      if variable e i ~below then begin
        finish row ~greater:false;
        let p = Order.moved order (Elements.primary e i) in
        if p lsr 24 >= 0x1b then Buffer.add_uint8 out 0x1b;
        write out ~bits:32 p;
        go (after_marks e (i + 1))
      end
      else begin
        Pace.at i;
        (match (Elements.tertiary e i lsr 6) land 3 with
        | 0 -> if Elements.weights e i <> 0 then one_more row
        | q -> finish row ~greater:true; Buffer.add_uint8 out (0xfc + q));
        go (i + 1)
      end
  in
  go 0;
  if below > 0 || Buffer.length out > empty then finish row ~greater:false

(* Code points as their differences, small ones in a byte: Unicode's BOCU, but in the order of the code points *)
let identical out cs n =
  let write_difference d =
    let tail n = Buffer.add_uint8 out (3 + n) in
    let rec digits n d = if n > 0 then begin digits (n - 1) (d / 253); tail (d mod 253) end in
    let lead first n d =
      (* the quotient is rounded down, so that what is left is not negative *)
      let size = match n with 1 -> 253 | 2 -> 64009 | _ -> 16194277 in
      let q = if d >= 0 then d / size else ((d + 1) / size) - 1 in
      Buffer.add_uint8 out (first q);
      digits n (d - (q * size))
    in
    if d >= -80 && d <= 80 then Buffer.add_uint8 out (0x81 + d)
    else if d > 0 then if d <= 10667 then lead (( + ) 210) 1 d else if d <= 192785 then lead (( + ) 252) 2 d else lead (fun _ -> 0xff) 3 d
    else if d >= -10668 then lead (( + ) 49) 1 d
    else if d >= -192786 then lead (( + ) 7) 2 d
    else lead (fun _ -> 3) 3 d
  in
  let last = ref 0 in
  for i = 0 to n - 1 do
    Pace.at i;
    let c = cs.(i) in
    if c = 0xfffe then begin Buffer.add_uint8 out 2; last := 0 end
    else begin
      let from = if !last >= 0x4e00 && !last < 0xa000 then 0x9fff - 10667 else (!last land lnot 0x7f) + 80 in
      write_difference (c - from);
      last := c
    end
  done

(* ---- the whole ---------------------------------------------------------------- *)

let make order (s : Settings.t) text =
  let out = Buffer.create (16 + (2 * String.length text)) in
  let all = Text.elements order ~normal:s.normalization ~numbers:s.numeric_ordering text in
  let below = match s.alternate with Non_ignorable -> 0 | Shifted -> if s.max_variable = Space then 0x05000000 else 0x0c000000 in
  let e = if below = 0 then all else without_variable all ~below in
  let level on write = if on then begin Buffer.add_uint8 out 1; write () end in
  primary out order e;
  level (s.strength >= 2) (fun () -> if s.backwards then accents_backwards out e 0 else accents out e 0 1 (Elements.length e));
  level s.case_level (fun () -> cases out e ~upper_first:(s.case_first = Upper) ~with_accents:(s.strength > 1));
  level (s.strength >= 3) (fun () -> tertiary out e (if s.case_level then Off else s.case_first));
  level (s.strength >= 4) (fun () -> quaternary out order all ~below);
  level (s.strength = 5) (fun () ->
      let cs, n = Text.characters order text in
      Text.put_marks_in_order order cs n;
      identical out cs n);
  Buffer.contents out

let collation order settings : Collation.t =
  let plain = Plain.table order settings and make = make order settings in
  { document = Settings.to_bson settings; key = (fun text -> match Plain.key plain text with Some key -> key | None -> make text); plain }
