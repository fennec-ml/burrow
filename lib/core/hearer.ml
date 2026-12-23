type 'e state =
  | Waiting of 'e list (* the latest first *)
  | Ready
  | Gone

type 'e t = { told : 'e -> unit; state : 'e state Atomic.t }

let contained f x = try f x with (Stack_overflow | Out_of_memory) as e -> raise e | _ -> ()
let create told = { told = contained told; state = Atomic.make (Waiting []) }

let rec tell t e =
  match Atomic.get t.state with
  | Ready -> t.told e
  | Gone -> ()
  | Waiting kept as before -> if not (Atomic.compare_and_set t.state before (Waiting (e :: kept))) then tell t e

let gone t = match Atomic.get t.state with Gone -> true | Waiting _ | Ready -> false

let rec ready t =
  match Atomic.get t.state with
  | Ready | Gone -> ()
  | Waiting [] as before -> if not (Atomic.compare_and_set t.state before Ready) then ready t
  | Waiting kept as before ->
    if Atomic.compare_and_set t.state before (Waiting []) then List.iter (fun e -> if not (gone t) then t.told e) (List.rev kept);
    ready t

let leave t = Atomic.set t.state Gone
