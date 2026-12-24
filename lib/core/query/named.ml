include Hashtbl.Make (struct
  type t = string

  let equal = String.equal
  let hash = Hashtbl.hash
end)

let of_list entries =
  let t = create (2 * List.length entries) in
  List.iter (fun (name, v) -> replace t name v) entries;
  t

let among names = mem (of_list (List.map (fun name -> (name, ())) names))
