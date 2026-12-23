let text_of text = match String.index_opt text '\000' with Some length -> String.sub text 0 length | None -> text

(* What a byte below 128 is: 'w' in a word, ' ' between words, '\'' the apostrophe. *)
let ascii = String.init 128 (fun code -> if code = 39 then '\'' else if Letters.separates code then ' ' else 'w')

let iter ~apostrophe text word =
  let stop = Option.value (String.index_opt text '\000') ~default:(String.length text) in
  let ends first last = if first < last then word first last in
  let rec go first at =
    if at >= stop then ends first stop
    else
      let c = String.unsafe_get text at in
      if c < '\128' then
        match String.unsafe_get ascii (Char.code c) with
        | 'w' -> go first (at + 1)
        | '\'' when apostrophe -> go first (at + 1)
        | _ ->
            ends first at;
            go (at + 1) (at + 1)
      else
        let letter = String.get_utf_8_uchar text at in
        let next = at + Uchar.utf_decode_length letter in
        if Letters.separates (Uchar.to_int (Uchar.utf_decode_uchar letter)) then begin
          ends first at;
          go next next
        end
        else go first next
  in
  go 0 0
