open Burrow_core

let%test "what comes before he is ready is kept, in order" =
  let got = ref [] in
  let h = Hearer.create (fun e -> got := e :: !got) in
  Hearer.tell h 1;
  Hearer.tell h 2;
  let before = !got = [] in
  Hearer.ready h;
  Hearer.tell h 3;
  before && List.rev !got = [ 1; 2; 3 ]

let%test "what comes while he is told of it comes after it" =
  let got = ref [] and self = ref None in
  let h = Hearer.create (fun e -> got := e :: !got; if e < 3 then Hearer.tell (Option.get !self) (e + 2)) in
  self := Some h;
  Hearer.tell h 1;
  Hearer.tell h 2;
  Hearer.ready h;
  List.rev !got = [ 1; 2; 3; 4 ]

let%test "whoever left is not told, even of what was kept" =
  let got = ref 0 in
  let h = Hearer.create (fun _ -> incr got) in
  Hearer.tell h 1;
  Hearer.leave h;
  Hearer.ready h;
  Hearer.tell h 2;
  !got = 0

let%test "one that raises is told of the next one all the same" =
  let got = ref [] in
  let h = Hearer.create (fun e -> got := e :: !got; if e = 1 then failwith "one") in
  Hearer.tell h 1;
  Hearer.ready h;
  Hearer.tell h 2;
  !got = [ 2; 1 ]

let () = exit (Hunt_unit.run ())
