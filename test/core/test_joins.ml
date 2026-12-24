(* A join asks for the same only once, as far as the answers find room. *)
open Burrow_core
open Hunt_unit
module Aggregate = Query.Aggregate

let d = Bson.doc
let i = Bson.int
let s = Bson.str

(* How often others are asked for by documents with these values, if an index leads to them and each question finds one of so many bytes. *)
let asked ?(bytes = 10) ?(value = i) values =
  let times = ref 0 in
  let run ~vars:_ _ ?asked:_ _ _ (out : Query.Output.writing) =
    incr times;
    ignore (out.push (d [ ("text", s (String.make bytes 'x')) ]));
    out.finish ()
  in
  let by_k = Query.Key.of_description (d [ ("key", d [ ("k", i 1) ]); ("name", s "k_1") ]) in
  let join = d [ ("$lookup", d [ ("from", s "others"); ("localField", s "k"); ("foreignField", s "k"); ("as", s "found") ]) ] in
  let host = { Aggregate.nobody with run; indexes = (fun _ -> [ by_k ]) } in
  let is_right doc = Bson.get_list doc "found" = Some [ d [ ("text", s (String.make bytes 'x')) ] ] in
  let into : Query.Output.writing = { push = (fun doc -> check "found" (is_right doc); true); finish = ignore } in
  ignore (Aggregate.run ~host ~into (Aggregate.compile [ join ]) (Seq.map (fun n -> d [ ("k", value n) ]) values));
  !times

let turns n ~of_ = Seq.init n (fun k -> k mod of_)
let is what expected got = check_eq what ~show:string_of_int ~expected ~got

let%test_unit "each value once" =
  is "a few" 10 (asked (turns 1000 ~of_:10));
  is "each its own" 1000 (asked (turns 1000 ~of_:1000))

let%test_unit "many values find room in the end" =
  let times = asked (turns 50_000 ~of_:5000) in
  check (Printf.sprintf "%d times, not much more than the first time for each" times) (times < 25_000)

let%test_unit "what is long is not kept" =
  is "short enough" 3 (asked ~bytes:100_000 (turns 30 ~of_:3));
  is "too long" 30 (asked ~bytes:200_000 (turns 30 ~of_:3));
  let long bytes n = s (String.make bytes 'x' ^ string_of_int n) in
  is "asked by what is short enough" 3 (asked ~value:(long 100_000) (turns 30 ~of_:3));
  is "asked by what is too long" 30 (asked ~value:(long 200_000) (turns 30 ~of_:3));
  is "or longer than any document" 2 (asked ~value:(Fun.const (Bson.Array [ i 1; long (Codec.most_bytes + 1) 0; i 2 ])) (turns 2 ~of_:1))
