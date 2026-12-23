type cell = { name : string; mutable value : Bson.t }

(* the newest first, and a table once they are more than a few *)
type t = { mutable cells : cell list; mutable size : int; mutable table : (string, cell) Hashtbl.t option }

let make () = { cells = []; size = 0; table = None }

let rec look name = function [] -> None | c :: rest -> if Bson.same_name c.name name then Some c else look name rest
let find t name = match t.table with None -> look name t.cells | Some table -> Hashtbl.find_opt table name

let set t (name, value) =
  match find t name with
  | Some cell -> cell.value <- value
  | None -> (
    let cell = { name; value } in
    t.cells <- cell :: t.cells;
    t.size <- t.size + 1;
    match t.table with
    | Some table -> Hashtbl.add table name cell
    | None when t.size > Wide.narrow ->
      let table = Hashtbl.create 64 in
      List.iter (fun c -> Hashtbl.add table c.name c) t.cells;
      t.table <- Some table
    | None -> ())

let fields t = List.rev_map (fun c -> (c.name, c.value)) t.cells

let of_list l =
  let t = make () in
  List.iter (set t) l;
  fields t
