let accumulator ?vars:_ _ = match Script.func (Script.make ()) "" ~kept:false [] with _ -> raise Not_found
let reducing = accumulator
