open Query

let header = 4
let pairs = header + (4 * 128)
let unsure = 0xff

let is_enough (s : Collation.settings) =
  s.strength <= 3 && s.alternate = Non_ignorable && not (s.case_level || s.numeric_ordering || (s.strength = 3 && s.case_first <> Off))

(* how many bytes the primary weight has, the bytes, and the third weight *)
let character order c =
  match Order.elements_of order c with
  | [] -> (0, 0, 0)
  | [ (primary, weights) ] when primary > 0 && weights lsr 16 = 0x0500 && weights land 0xff = 0 && not (Order.compressible primary) ->
    let p = Order.moved order primary and third = (weights lsr 8) land 0x3f in
    if p land 0xffff <> 0 then (unsure, 0, 0)
    else ((if (p lsr 16) land 0xff = 0 then 1 else 2), p lsr 16, if third > 5 then third + 0xc0 else third)
  | _ -> (unsure, 0, 0)

let table order settings =
  if not (is_enough settings) then ""
  else begin
    let is_pair a b = Order.begins_longer (Order.find order a) && Order.step order a b >= 0 in
    let all = List.init 128 Fun.id in
    let bits = Bytes.make 2048 '\000' and some = ref false in
    let mark a b =
      if is_pair a b then begin
        let i = (a * 128) + b in
        Bytes.set_uint8 bits (i / 8) (Bytes.get_uint8 bits (i / 8) lor (1 lsl (i mod 8)));
        some := true
      end
    in
    List.iter (fun a -> List.iter (mark a) all) all;
    let t = Buffer.create pairs in
    List.iter (Buffer.add_uint8 t) [ settings.strength; Bool.to_int !some; 0; 0 ];
    List.iter (fun c -> let n, p, third = character order c in Buffer.add_uint8 t n; Buffer.add_uint16_be t p; Buffer.add_uint8 t third) all;
    if !some then Buffer.add_bytes t bits;
    Buffer.contents t
  end

(* what many weights in a row that are as usual are written as, see Sort_key *)
let put_row key at n ~low ~most ~last =
  for i = 0 to (n / most) - 1 do Bytes.set_uint8 key (at + i) (low + most - 1) done;
  Bytes.set_uint8 key (at + (n / most)) (last (n mod most));
  at + (n / most) + 1

let key table text =
  let n = String.length text in
  let entry i = header + (4 * Char.code (String.unsafe_get text i)) in
  let may_pair = table <> "" && String.get_uint8 table 1 = 1 in
  let is_pair i =
    let bit = (128 * Char.code text.[i - 1]) + Char.code text.[i] in
    String.get_uint8 table (pairs + (bit / 8)) land (1 lsl (bit mod 8)) <> 0
  in
  let key = Bytes.create ((4 * n) + 8) in
  (* the primary weights; how many there are, and where they end *)
  let rec letters i at count =
    if i = n then third at count
    else if String.unsafe_get text i > '\127' then None
    else
      let e = entry i in
      match String.get_uint8 table e with
      | size when size = unsure || (may_pair && i > 0 && is_pair i) -> None
      | 0 -> letters (i + 1) at count
      | size -> Bytes.set_uint16_be key at (String.get_uint16_be table (e + 1)); letters (i + 1) (at + size) (count + 1)
  and third at count =
    let level = String.get_uint8 table 0 in
    if level = 1 then Some (Bytes.sub_string key 0 at)
    else begin
      Bytes.set_uint8 key at 1;
      let at = if count = 0 then at + 1 else put_row key (at + 1) (count - 1) ~low:5 ~most:33 ~last:(( + ) 5) in
      if level = 2 then Some (Bytes.sub_string key 0 at) else begin Bytes.set_uint8 key at 1; capitals 0 (at + 1) 0 end
    end
  and capitals i at small =
    if i = n then Some (Bytes.sub_string key 0 (if small = 0 then at else put_row key at (small - 1) ~low:5 ~most:97 ~last:(( + ) 5)))
    else
      match String.get_uint8 table (entry i + 3) with
      | 0 -> capitals (i + 1) at small
      | 5 -> capitals (i + 1) at (small + 1)
      | weight ->
        let at = if small = 0 then at else put_row key at (small - 1) ~low:5 ~most:97 ~last:(( - ) 0xc5) in
        Bytes.set_uint8 key at weight;
        capitals (i + 1) (at + 1) 0
  in
  if table = "" then None else letters 0 0 0
