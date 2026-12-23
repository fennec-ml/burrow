(* Bytes that are no character count as one, up to as many as the first of them says that belong together. *)
let unreadable text i =
  let first = Char.code text.[i] in
  let more = if first < 0xc0 || first >= 0xfe then 0 else if first < 0xe0 then 1 else if first < 0xf0 then 2 else if first < 0xf8 then 3 else if first < 0xfc then 4 else 5 in
  let rec go n = if n <= more && i + n < String.length text && Char.code text.[i + n] land 0xc0 = 0x80 then go (n + 1) else n in
  go 1

(* The characters of a text: composed ones taken apart, and U+FFFD for what is none. ICU keeps an order for the composed ones as well, which
   does not know what a mark after them makes of them: there ċ with a grave accent in Lithuanian and ơ with a circumflex in Vietnamese differ
   from the same text written apart. Here they are the same, and as ICU has it written apart. *)
let characters order text =
  let all = Array.make (2 * String.length text) 0 and n = ref 0 in
  let put c = all.(!n) <- c; incr n in
  let from = Order.elements order in
  let rec go i =
    if i < String.length text then begin
      let d = String.get_utf_8_uchar text i in
      let c = Uchar.to_int (Uchar.utf_decode_uchar d) in
      let e = Order.find order c in
      if e <> Order.unknown && Order.composed e then for i = Order.at e to Order.at e + Order.count e - 1 do put (Elements.primary from i) done
      else if c >= 0xac00 && c < 0xd7a4 then begin
        let s = c - 0xac00 in
        put (0x1100 + (s / 588));
        put (0x1161 + (s / 28 mod 21));
        if s mod 28 > 0 then put (0x11a7 + (s mod 28))
      end
      else put c;
      go (i + if Uchar.utf_decode_is_valid d then Uchar.utf_decode_length d else unreadable text i)
    end
  in
  go 0;
  (all, !n)

(* marks that follow each other are sorted by their class *)
let put_marks_in_order order cs n =
  for i = 1 to n - 1 do
    let c = cs.(i) in
    let class_ = Order.class_of order c in
    if class_ > 0 then begin
      let j = ref i in
      while !j > 0 && Order.class_of order cs.(!j - 1) > class_ do cs.(!j) <- cs.(!j - 1); decr j done;
      cs.(!j) <- c
    end
  done

let add order out entry = Elements.append out (Order.elements order) ~at:(Order.at entry) ~count:(Order.count entry)

let add_character order out c =
  match Order.find order c with e when e = Order.unknown -> Elements.add out (Order.implicit c) Elements.common | e -> add order out e

(* The longest text from [i] on that has elements of its own. If marks stand between it and one more that belongs to it, and neither
   is of a class that could not change places with it, they wait: they are put behind it. Returns where to go on. *)
let longest order out cs n i =
  let rec straight node at best =
    let node = if at < n then Order.step order node cs.(at) else -1 in
    if node < 0 then best
    else match Order.ending order node with e when e = Order.unknown -> straight node (at + 1) best | e -> straight node (at + 1) (e, node, at + 1)
  in
  let entry, node, until = straight cs.(i) (i + 1) (Order.find order cs.(i), cs.(i), i + 1) in
  let rec over node entry at class_ last =
    let c = if at < n then Order.class_of order cs.(at) else 0 in
    if c = 0 then (entry, last)
    else
      let next = if c > class_ then Order.step order node cs.(at) else -1 in
      match if next < 0 then Order.unknown else Order.ending order next with
      | e when e = Order.unknown -> over node entry (at + 1) c last
      | e -> cs.(at) <- -1; over next e (at + 1) class_ at
  in
  let entry, last = over node entry until 0 (-1) in
  add order out entry;
  let rec waiting from until to_ =
    if from < until then to_ + 1 else if cs.(from) < 0 then waiting (from - 1) until to_ else begin cs.(to_) <- cs.(from); waiting (from - 1) until (to_ - 1) end
  in
  if last < 0 then until else waiting last until last

let number order cs n i =
  let digits = Buffer.create 8 in
  let rec go i =
    match if i < n then Order.digit order cs.(i) else -1 with
    | -1 -> (Buffer.contents digits, i)
    | d -> Buffer.add_uint8 digits (48 + d); go (i + 1)
  in
  go i

let elements order ~normal ~numbers text =
  let cs, n = characters order text in
  if normal then put_marks_in_order order cs n;
  let out = Elements.create (n + 1) in
  let rec go i =
    if i < n then
      let c = cs.(i) in
      if numbers && Order.digit order c >= 0 then begin
        let digits, next = number order cs n i in
        Numbers.add out digits;
        go next
      end
      else
        match Order.find order c with
        | e when e <> Order.unknown && Order.begins_longer e -> go (longest order out cs n i)
        | _ -> add_character order out c; go (i + 1)
  in
  go 0;
  out
