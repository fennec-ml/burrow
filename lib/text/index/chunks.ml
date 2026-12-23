type 'a t = { make : unit -> 'a; all : (int, 'a) Hashtbl.t; mutable last : (int * 'a) option }

let create make = { make; all = Hashtbl.create 16; last = None }

let find t number =
  match t.last with
  | Some (last, chunk) when last = number -> Some chunk
  | _ ->
      let found = Hashtbl.find_opt t.all number in
      Option.iter (fun chunk -> t.last <- Some (number, chunk)) found;
      found

let get t number =
  match find t number with
  | Some chunk -> chunk
  | None ->
      let chunk = t.make () in
      Hashtbl.add t.all number chunk;
      t.last <- Some (number, chunk);
      chunk
