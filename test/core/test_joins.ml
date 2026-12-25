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

(* The same text for all of them, which is counted for each. *)
let of_a_megabyte = s (String.make 1_000_000 'x')

(* How often others are asked for by so many documents, if there are two of them for each [k]. What is found has to be right in any case. *)
let times ?(ours = Bson.Null) ~text many stage found =
  let others = List.init (2 * many) (fun n -> d [ ("_id", i n); ("k", i (n / 2)); ("text", text) ]) and times = ref 0 in
  let host = Aggregate.among (fun _ () -> incr times; List.to_seq others ()) in
  let docs = List.init many (fun k -> d [ ("k", i k); ("ours", ours) ]) in
  let made = Aggregate.run ~host (Aggregate.compile [ stage ]) (List.to_seq docs) in
  let is_right k doc = Bson.get_list doc "found" = Some (List.filter (found k) others) in
  check "each has its own" (List.length made = many && List.for_all Fun.id (List.mapi is_right made));
  !times

let%test_unit "not too much is held at once" =
  let small = s "x" and large = of_a_megabyte in
  let of_k k other = Bson.get_int other "k" = Some k in
  let lookup = d [ ("$lookup", d [ ("from", s "others"); ("localField", s "k"); ("foreignField", s "k"); ("as", s "found") ]) ] in
  (* two megabytes for each: 128 of them are asked for again in halves until it is no more than 100 MB, and those after them are fewer from the beginning *)
  let is_in_parts what n = check (Printf.sprintf "%s: %d times" what n) (n >= 7 && n <= 14) in
  is "found for many" 2 (times ~text:small 200 lookup of_k);
  is_in_parts "for some of them" (times ~text:large 200 lookup of_k);
  let from_there = [ ("startWith", s "$k"); ("connectFromField", s "none"); ("connectToField", s "k") ] in
  let graph = d [ ("$graphLookup", d (("from", s "others") :: ("as", s "found") :: from_there)) ] in
  is "reached by many" 2 (times ~text:small 200 graph of_k);
  is_in_parts "by some of them" (times ~text:large 200 graph of_k);
  let either = d [ ("$or", Bson.Array [ d [ ("$lt", Bson.Array [ s "$k"; i 2 ]) ]; d [ ("$eq", Bson.Array [ s "$k"; s "$$k" ]) ] ]) ] in
  let pipeline = Bson.Array [ d [ ("$match", d [ ("$expr", either) ]) ] ] in
  let once = d [ ("$lookup", d [ ("from", s "others"); ("let", d [ ("k", s "$k") ]); ("pipeline", pipeline); ("as", s "found") ]) ] in
  let first_or k other = of_k k other || Option.get (Bson.get_int other "k") < 2 in
  is "kept for all" 1 (times ~text:small 60 once first_or);
  is "asked for by each" 61 (times ~text:large 60 once first_or);
  is "large ones that look for others" 10 (times ~ours:(s (String.make 10_000_000 'x')) ~text:small 100 lookup of_k)
