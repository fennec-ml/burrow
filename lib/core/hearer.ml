type 'e state =
  | Waiting of 'e list (* the latest first *)
  | Ready
  | Gone

type 'e t = { told : 'e -> unit; state : 'e state Atomic.t }

let contained f x = try f x with _ -> ()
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

let%test "what comes before it is ready is kept, in order" =
  let got = ref [] in
  let h = create (fun e -> got := e :: !got) in
  tell h 1;
  tell h 2;
  let before = !got = [] in
  ready h;
  tell h 3;
  before && List.rev !got = [ 1; 2; 3 ]

let%test "what comes while it is told of something comes after that" =
  let got = ref [] and self = ref None in
  let h = create (fun e -> got := e :: !got; if e < 3 then tell (Option.get !self) (e + 2)) in
  self := Some h;
  tell h 1;
  tell h 2;
  ready h;
  List.rev !got = [ 1; 2; 3; 4 ]

let%test "one that raises is told of the next one all the same" =
  let got = ref [] in
  let h = create (fun e -> got := e :: !got; if e = 1 then failwith "one") in
  tell h 1;
  ready h;
  tell h 2;
  !got = [ 2; 1 ]

let leave t = Atomic.set t.state Gone

let%test "whoever left is not told, even of what was kept" =
  let got = ref 0 in
  let h = create (fun _ -> incr got) in
  tell h 1;
  leave h;
  ready h;
  tell h 2;
  !got = 0
