(* They lie in [items] from [start] on. The [loose] ones at the end are not in their place yet. *)
type 'a t = { compare : 'a -> 'a -> int; mutable items : 'a array; mutable start : int; mutable size : int; mutable loose : int }

let make compare = { compare; items = [||]; start = 0; size = 0; loose = 0 }
let size t = t.size

let add t x =
  if t.start + t.size = Array.length t.items then begin
    let items = if 2 * t.size >= Array.length t.items then Array.make (Int.max 8 (4 * t.size)) x else t.items in
    Array.blit t.items t.start items 0 t.size;
    t.items <- items;
    t.start <- 0
  end;
  t.items.(t.start + t.size) <- x;
  t.size <- t.size + 1;
  t.loose <- t.loose + 1

(* the first place in the sorted part before [high] that comes after [x], or with [equal] is not before it *)
let rec search t x ~equal low high =
  if low = high then low
  else
    let middle = (low + high) / 2 in
    let c = t.compare t.items.(middle) x in
    if c < 0 || (c = 0 && not equal) then search t x ~equal (middle + 1) high else search t x ~equal low middle

let settle t =
  let last = t.start + t.size - 1 in
  if t.loose > 16 && t.loose > t.size / 16 then begin
    t.items <- Array.sub t.items t.start t.size;
    t.start <- 0;
    Array.stable_sort t.compare t.items
  end
  else
    for i = last - t.loose + 1 to last do
      let x = t.items.(i) in
      if i > t.start && t.compare t.items.(i - 1) x > 0 then begin
        let place = search t x ~equal:false t.start i in
        Array.blit t.items place t.items (place + 1) (i - place);
        t.items.(place) <- x
      end
    done;
  t.loose <- 0

let get t i =
  if t.loose > 0 then settle t;
  t.items.(t.start + i)

let remove t x =
  if t.loose > 0 then settle t;
  let place = search t x ~equal:true t.start (t.start + t.size) in
  if place = t.start then t.start <- place + 1 else Array.blit t.items (place + 1) t.items place (t.start + t.size - place - 1);
  t.size <- t.size - 1
