open Burrow

let most = 10
let await (ask : Ask.t) holder = Running.(waiting ask.running (fun () -> in_turn ask.running (fun come -> Engine.await_end holder; come ())))
let while_used ask names = Option.iter (fun engine -> List.iter (await ask) (Engine.holders engine names)) (Ask.engine_opt ask)

let writing wait f =
  let rec go left = match f ~heeds:(left > 0) with v -> v | exception Engine.Held holder -> wait holder; go (left - 1) in
  go most
