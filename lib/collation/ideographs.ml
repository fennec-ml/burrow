(* They come in blocks of characters that follow each other, which are sorted into one another by radicals and strokes. The table goes
   through all of them in their order: from which block the next ones are, how many, and whether that block goes on where it stopped. *)
let blocks = [| 0x3400; 0x4e00; 0xf900; 0x20000; 0x2a700; 0x2b740; 0x2b820 |]

(* the first character of each run with its rank, sorted by the character *)
let runs =
  Once.make (fun () ->
      let r = Packed.read Root_table.ideographs in
      let next = Array.copy blocks and rank = ref 0 and all = ref [] in
      Packed.each r (fun () ->
          let n = Packed.number r in
          let block = n / 2 mod 8 and count = (n / 16) + 1 in
          let first = next.(block) + if n land 1 = 1 then Packed.signed r else 0 in
          all := (first, !rank) :: !all;
          next.(block) <- first + count;
          rank := !rank + count);
      let all = Array.of_list !all in
      Array.sort compare all;
      all)

let among c =
  (c >= 0x3400 && c < 0x4db6) || (c >= 0x4e00 && c < 0x9fd6) || (c >= 0x20000 && c < 0x2a6d7) || (c >= 0x2a700 && c < 0x2b735)
  || (c >= 0x2b740 && c < 0x2b81e) || (c >= 0x2b820 && c < 0x2cea2)
  || match c with 0xfa0e | 0xfa0f | 0xfa11 | 0xfa13 | 0xfa14 | 0xfa1f | 0xfa21 | 0xfa23 | 0xfa24 | 0xfa27 | 0xfa28 | 0xfa29 -> true | _ -> false

let rank c =
  let runs = Once.get runs in
  let rec find low high =
    if high - low = 1 then low
    else
      let middle = (low + high) / 2 in
      if fst runs.(middle) <= c then find middle high else find low middle
  in
  let first, rank = runs.(find 0 (Array.length runs)) in
  rank + c - first

let primary rank =
  let n = 2 * rank in
  ((0xfb + (n / 64516)) lsl 24) lor ((2 + (n / 254 mod 254)) lsl 16) lor ((2 + (n mod 254)) lsl 8)
