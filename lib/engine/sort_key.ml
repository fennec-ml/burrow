open Query

let encoded (v, down) = let e = Key_codec.encode v in if down then Key_codec.complement e else e
let of_values values = String.concat "" (List.map encoded values)
let of_document order doc = of_values (Sorter.keys order doc)
