let narrow = 16
let few l = List.compare_length_with l narrow <= 0

type 'a found = Nowhere | At of int * 'a
type 'a t = { fields : (string * 'a) list; mutable asked : int; mutable table : (string, 'a found) Hashtbl.t option }

let of_fields fields = { fields; asked = 0; table = None }

let table_of fields =
  let table = Hashtbl.create 256 in
  List.iteri (fun i (name, v) -> Pace.at i; if not (Hashtbl.mem table name) then Hashtbl.add table name (At (i, v))) fields;
  table

let rec search i name = function [] -> Nowhere | (k, v) :: rest -> if String.equal k name then At (i, v) else search (i + 1) name rest

let find_in_many t name =
  Pace.now ();
  let table = match t.table with Some table -> table | None -> let table = table_of t.fields in t.table <- Some table; table in
  Option.value ~default:Nowhere (Hashtbl.find_opt table name)

let[@inline] find t name =
  if t.asked < narrow then (t.asked <- t.asked + 1; search 0 name t.fields) else if few t.fields then search 0 name t.fields else find_in_many t name
