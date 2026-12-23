type t = { named : (string * Bson.t ref) list; fixed : bool; collation : Collation.t option; said : bool; scored : bool }

let none = { named = []; fixed = false; collation = None; said = false; scored = false }

let collated spec t =
  match spec with None | Some (Bson.Document []) -> t | Some spec -> { t with collation = Collation.of_bson spec; said = true }

let make ?collation named = collated collation { none with named }
let within usual t = if t.said || Option.is_none usual then t else { t with collation = usual }
let and_ named t = { t with named = named @ t.named; fixed = false }
