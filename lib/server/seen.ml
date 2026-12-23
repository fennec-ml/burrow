open Burrow

type statement = { index : int; effort : Effort.t; seconds : float; result : (Retries.result, Answer.error) result }
type misfit = { index : int; ns : string; document : Bson.t; rule : Bson.t; collation : Query.Collation.t option; taken : bool }

type t = {
  mutable effort : Effort.t;
  each : bool;
  mutable statements : statement list;
  mutable misfits : misfit list;
  mutable origin : Bson.t option;
}

let start ?stages ~each () = { effort = Effort.make ?stages (); each; statements = []; misfits = []; origin = None }
let goes_on t cmd = t.origin <- Some cmd
let origin t = t.origin
let effort t = t.effort
let statements t = List.sort (fun (a : statement) (b : statement) -> Int.compare a.index b.index) t.statements
let efforts t = match statements t with [] -> [ t.effort ] | statements -> List.map (fun (s : statement) -> s.effort) statements

let misfit t m = t.misfits <- m :: t.misfits
let misfits t = List.rev t.misfits
let no_misfits t index = t.misfits <- List.filter (fun (m : misfit) -> m.index <> index) t.misfits

let statement t index f =
  if not t.each then f ()
  else begin
    let effort = Effort.make () and began = Unix.gettimeofday () in
    t.effort <- effort;
    let result = f () in
    let seen = { index; effort; seconds = Unix.gettimeofday () -. began; result } in
    t.statements <- seen :: List.filter (fun (s : statement) -> s.index <> index) t.statements;
    result
  end
