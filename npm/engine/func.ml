let text ~wrong:_ ~computed:_ _ = ""
let read _ = match Script.func (Script.make ()) "" [] with _ -> raise Not_found
