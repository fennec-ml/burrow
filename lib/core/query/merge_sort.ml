(* What is sorted are pairs of numbers, which lie in one array: the prefix of an item, and its place. *)
let rec copy (from : int array) i (into : int array) k high =
  if k < high then begin
    into.(k) <- from.(i);
    copy from (i + 1) into (k + 1) high
  end

(* [p] and [q] are the prefixes at [i] and [j] *)
let rec merge before (from : int array) i p middle j q high (into : int array) k =
  if p < q || (p = q && before from.(i + 1) from.(j + 1)) then begin
    into.(k) <- p;
    into.(k + 1) <- from.(i + 1);
    let i = i + 2 in
    if i < middle then merge before from i from.(i) middle j q high into (k + 2) else copy from j into (k + 2) high
  end
  else begin
    into.(k) <- q;
    into.(k + 1) <- from.(j + 1);
    let j = j + 2 in
    if j < high then merge before from i p middle j from.(j) high into (k + 2) else copy from i into (k + 2) high
  end

(* Both hold the same. What is sorted in [spare] comes together in [pairs]. *)
let rec sort before pairs spare low high =
  if high - low > 2 then begin
    let middle = low + ((high - low) / 4 * 2) in
    sort before spare pairs low middle;
    sort before spare pairs middle high;
    Pace.after ((high - low) / 2);
    let p = spare.(middle - 2) and q = spare.(middle) in
    if p < q || (p = q && before spare.(middle - 1) spare.(middle + 1)) then copy spare low pairs low high
    else merge before spare low spare.(low) middle middle q high pairs low
  end

let by ~prefix compare items =
  let n = Array.length items in
  let pairs = Array.make (2 * n) 0 in
  for i = 0 to n - 1 do
    pairs.(2 * i) <- prefix items.(i);
    pairs.((2 * i) + 1) <- i
  done;
  let compared = ref 0 in
  let before i j = incr compared; Pace.at !compared; compare items.(i) items.(j) <= 0 in
  sort before pairs (Array.copy pairs) 0 (2 * n);
  Array.init n (fun k -> items.(pairs.((2 * k) + 1)))
