type 'a heap = { compare : 'a -> 'a -> int; items : 'a array; mutable size : int }

(* nothing at [i] comes after what is at [2i + 1] and [2i + 2] *)
let rec sink ({ compare; items; size } as heap) at =
  let child = (2 * at) + 1 in
  if child < size then begin
    let child = if child + 1 < size && compare items.(child + 1) items.(child) < 0 then child + 1 else child in
    if compare items.(child) items.(at) < 0 then begin
      let item = items.(at) in
      items.(at) <- items.(child);
      items.(child) <- item;
      sink heap child
    end
  end

let heap compare items =
  let heap = { compare; items; size = Array.length items } in
  for at = (heap.size / 2) - 1 downto 0 do sink heap at done;
  heap

let first { items; size; _ } = if size = 0 then None else Some items.(0)

let replace heap item =
  heap.items.(0) <- item;
  sink heap 0

let drop heap =
  heap.size <- heap.size - 1;
  if heap.size > 0 then replace heap heap.items.(heap.size)

let in_order compare items =
  let heap = heap compare items in
  let next () =
    let next = first heap in
    if next <> None then drop heap;
    next
  in
  Seq.of_dispenser next
