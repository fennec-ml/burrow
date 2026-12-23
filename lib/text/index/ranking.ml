(* A heap: nothing at [i] comes after what is at [2i + 1] and [2i + 2]. *)
let rec sink compare heap size at =
  let child = (2 * at) + 1 in
  if child < size then begin
    let child = if child + 1 < size && compare heap.(child + 1) heap.(child) < 0 then child + 1 else child in
    if compare heap.(child) heap.(at) < 0 then begin
      let x = heap.(at) in
      heap.(at) <- heap.(child);
      heap.(child) <- x;
      sink compare heap size child
    end
  end

let in_order compare heap =
  let size = ref (Array.length heap) in
  let next () =
    if !size = 0 then None
    else begin
      let first = heap.(0) in
      decr size;
      heap.(0) <- heap.(!size);
      sink compare heap !size 0;
      Some first
    end
  in
  for at = (!size / 2) - 1 downto 0 do sink compare heap !size at done;
  Seq.of_dispenser next
