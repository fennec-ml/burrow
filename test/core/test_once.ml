(* What several domains ask for at the same time. *)
open Burrow_core__

(* whoever makes it waits until all of them are about to ask, and a little longer *)
let asked_by_four make =
  let there = Atomic.make 0 in
  let wait () = while Atomic.get there < 4 do Domain.cpu_relax () done; for _ = 1 to 100_000 do Domain.cpu_relax () done in
  let it = Once.make (fun () -> wait (); make ()) in
  List.map Domain.join (List.init 4 (fun _ -> Domain.spawn (fun () -> Atomic.incr there; Once.get it)))

let%test "each gets it, whoever makes it" = asked_by_four (fun () -> "it") = List.init 4 (fun _ -> "it")

let%test "and then it is made no more" =
  let made = ref 0 in
  let it = Once.make (fun () -> incr made; !made) in
  Once.get it = 1 && Once.get it = 1

let hash () =
  Query.Expr.run (Query.Expr.compile (Bson.doc [ ("$hexHash", Bson.doc [ ("input", Bson.str "$a"); ("algorithm", Bson.str "sha256") ]) ])) (Bson.doc [ ("a", Bson.str "abc") ])

let%test "the first hashes of all can be made by several" =
  let all = List.map Domain.join (List.init 4 (fun _ -> Domain.spawn hash)) in
  List.for_all (fun v -> v = Bson.str "BA7816BF8F01CFEA414140DE5DAE2223B00361A396177A9CB410FF61F20015AD") all
