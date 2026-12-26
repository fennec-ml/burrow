let text ~wrong:_ ~computed:_ _ = ""
let read _ = match Script.func (Script.make ()) "" ~kept:false [] with _ -> raise Not_found
let emitting = read
