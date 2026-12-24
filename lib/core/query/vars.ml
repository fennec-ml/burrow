module Names = Map.Make (String)

type known = There | Before | Lost
type t = {
  named : Bson.t ref Names.t;
  fixed : bool;
  collation : Collation.t option;
  said : bool;
  meta : (string * known) list;
  scripts : Script.t option;
  conditions : bool;
}

let none = { named = Names.empty; fixed = false; collation = None; said = false; meta = []; scripts = None; conditions = false }
let scripted ?stored ?scope t = { t with scripts = Some (Script.make ?stored ?scope ()); conditions = true }

let collated spec t =
  match spec with None | Some (Bson.Document []) -> t | Some spec -> { t with collation = Collation.of_bson spec; said = true }

let and_ ?(fixed = false) named t = { t with named = List.fold_left (fun all (name, v) -> Names.add name v all) t.named named; fixed }
let make ?collation named = and_ named (collated collation none)
let within usual t = if t.said || Option.is_none usual then t else { t with collation = usual }
let find t name = Names.find_opt name t.named
