let accumulator ?vars:_ _ = match Script.func (Script.make ()) "" [] with _ -> raise Not_found
