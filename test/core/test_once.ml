(* What several domains or fibers ask for at the same time. *)
open Burrow_core__
open Hunt_unit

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

(* Pipelines that have to remember of each document what they are at. *)
let remembering =
  [ ("$lookup", {|{"$lookup": {"from": "others", "let": {"n": "$n"}, "pipeline": [{"$match": {"$expr": {"$lt": ["$n", {"$add": ["$$n", {"$size": {"$range": [0, 2]}}]}]}}}], "as": "l"}}|});
    ("$redact", {|{"$redact": {"$cond": [{"$and": [{"$gt": [{"$size": {"$range": [0, 3]}}, 1]}, {"$lt": ["$$ROOT.n", 5]}]}, "$$DESCEND", "$$PRUNE"]}}|});
    ("$setWindowFields", {|{"$setWindowFields": {"sortBy": {"n": 1}, "output": {"a": {"$sum": "$n"}, "b": {"$push": "$n", "window": {"documents": [-1, 0]}}}}}|}) ]

let numbered from = List.init 4 (fun k -> Bson.doc [ ("n", Bson.int (from + k)); ("in", Bson.doc [ ("n", Bson.int 0) ]) ])

let%test_unit "a pipeline that several run at the same time" =
  let others = Query.Aggregate.among (fun _ -> List.to_seq (numbered 0)) and turns = !Query.Pace.turns in
  let run pipeline from = Query.Aggregate.run ~host:others pipeline (List.to_seq (numbered from)) in
  let is_right (what, stage) =
    let compile () = Query.Aggregate.compile [ Ejson.of_string stage ] in
    let low = run (compile ()) 0 and high = run (compile ()) 9 and shared = compile () in
    (* as fibers do it: whenever one makes room, another one runs it for other documents *)
    let rec another () =
      Query.Pace.make_room := ignore;
      check (what ^ ", in the middle of another run") (run shared 9 = high);
      Query.Pace.make_room := another
    in
    Query.Pace.turns := 1;
    Query.Pace.make_room := another;
    let got = Fun.protect (fun () -> run shared 0) ~finally:(fun () -> Query.Pace.turns := turns; Query.Pace.make_room := ignore) in
    check (what ^ ", with other runs in between") (got = low);
    let domain k =
      let from, expected = if k land 1 = 0 then (0, low) else (9, high) in
      Domain.spawn (fun () -> List.for_all (fun _ -> run shared from = expected) (List.init 2000 Fun.id))
    in
    check (what ^ ", in several domains") (List.for_all Domain.join (List.init 4 domain))
  in
  List.iter is_right remembering
