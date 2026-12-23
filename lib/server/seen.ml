open Burrow

type statement = { index : int; effort : Effort.t; seconds : float; result : (Retries.result, Answer.error) result }
type t = { mutable effort : Effort.t; each : bool; mutable statements : statement list; mutable origin : Bson.t option }

let start ?stages ~each () = { effort = Effort.make ?stages (); each; statements = []; origin = None }
let goes_on t cmd = t.origin <- Some cmd
let origin t = t.origin
let effort t = t.effort
let statements t = List.sort (fun a b -> Int.compare a.index b.index) t.statements
let efforts t = match statements t with [] -> [ t.effort ] | statements -> List.map (fun (s : statement) -> s.effort) statements

let statement t index f =
  if not t.each then f ()
  else begin
    let effort = Effort.make () and began = Unix.gettimeofday () in
    t.effort <- effort;
    let result = f () in
    let seen = { index; effort; seconds = Unix.gettimeofday () -. began; result } in
    t.statements <- seen :: List.filter (fun s -> s.index <> index) t.statements;
    result
  end
