type t = { mutable made : Bson.t list; (* the last first *) mutable again : Bson.t list }

let start () = { made = []; again = [] }
let rewind t = t.again <- List.rev t.made

let value t f =
  match t.again with
  | v :: rest -> t.again <- rest; v
  | [] -> let v = f () in t.made <- v :: t.made; v
