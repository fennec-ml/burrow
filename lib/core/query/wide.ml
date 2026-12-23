let narrow = 16
let few l = List.compare_length_with l narrow <= 0
let rec search l name = match l with [] -> None | ((k, _) as field) :: rest -> if Bson.same_name k name then Some field else search rest name

let finder ~asked fields =
  if asked <= narrow || few fields then search fields
  else begin
    let table = Hashtbl.create 256 in
    List.iteri (fun i ((name, _) as field) -> Pace.at i; if not (Hashtbl.mem table name) then Hashtbl.add table name field) fields;
    Hashtbl.find_opt table
  end
