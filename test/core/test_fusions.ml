(* A fusion against its parts, each run for itself and added up here, and what lies beside a document, which nobody may see. *)
open Burrow_core
open Hunt_unit
module Aggregate = Query.Aggregate

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let l docs = Bson.Array docs
let run ?host stages docs = Aggregate.run ?host (Aggregate.compile stages) (List.to_seq docs)
let below state n = Random.State.int state n
let one state l = List.nth l (below state (List.length l))
let maybe state part = Random.State.float state 1. < part
let some state part stage = if maybe state part then [ stage () ] else []
let meta name = d [ ("$meta", s name) ]

let docs state =
  let value most = if maybe state 0.5 then i (below state most - 2) else Bson.Float (float_of_int (below state (2 * most)) /. 2.) in
  let field name most = if maybe state 0.15 then [] else [ (name, value most) ] in
  List.init (below state 40) (fun n -> d ((("_id", i n) :: field "a" 6) @ field "b" 30))

let selecting state = d [ ("$match", d [ ("b", d [ ("$gt", i (below state 15)) ]) ]) ]
let limiting state () = d [ ("$limit", i (1 + below state 20)) ]

(* ---- added up here ------------------------------------------------------------------------------------------ *)

let number v = Option.value ~default:0. (Option.bind v Bson.as_float)

(* What each document that one of the pipelines finds is worth there. *)
type found = (Bson.t * float) list

let places field docs : found =
  let place (found, before, rank) (n, doc) =
    let key = Option.value ~default:Bson.Null (Bson.get doc field) in
    let rank = if Option.fold ~none:false ~some:(fun before -> Bson.compare before key = 0) before then rank else n + 1 in
    ((Bson.field "_id" (Bson.fields doc) |> Option.get, 1. /. float_of_int (60 + rank)) :: found, Some key, rank)
  in
  let found, _, _ = List.fold_left place ([], None, 0) (List.mapi (fun n doc -> (n, doc)) docs) in
  found

let scaled values =
  let least = List.fold_left Float.min infinity values and most = List.fold_left Float.max neg_infinity values in
  fun v -> if least = most then 0. else (v -. least) /. (most -. least)

let normal how weight (found : found) : found =
  let weighed (id, v) = (id, v *. weight) in
  match how with
  | "sigmoid" -> List.map (fun (id, v) -> weighed (id, 1. /. (1. +. exp (-.v)))) found
  | "minMaxScaler" -> let found = List.map weighed found in let scale = scaled (List.map snd found) in List.map (fun (id, v) -> (id, scale v)) found
  | _ -> List.map weighed found

(* The best first, and those with the same by their _id. *)
let together (parts : found list) =
  let worth id part = List.fold_left (fun best (other, v) -> if other = id then Float.max best v else best) 0. part in
  let ids = List.sort_uniq Bson.compare (List.concat_map (List.map fst) parts) in
  let all = List.map (fun id -> (id, List.fold_left (fun sum part -> sum +. worth id part) 0. parts)) ids in
  List.stable_sort (fun (_, a) (_, b) -> Float.compare b a) (List.map (fun (id, v) -> (id, Float.round (v *. 1e9))) all)

let agree what expected got =
  let show l = String.concat " " (List.map (fun (id, v) -> Printf.sprintf "%s:%.0f" (Bson.to_string id) v) l) in
  let got = List.map (fun doc -> (Option.get (Bson.get doc "_id"), Float.round (number (Bson.get doc "s") *. 1e9))) got in
  (* those that are the same but for the last bits come in any order *)
  let by_id = List.sort (fun (a, _) (b, _) -> Bson.compare a b) in
  check_eq what ~show ~expected:(by_id expected) ~got:(by_id got);
  check (what ^ ", the best first") (List.map snd expected = List.map snd got)

let see = d [ ("$project", d [ ("s", meta "score") ]) ]
let names state = List.filteri (fun n _ -> n <= below state 4) [ "a"; "Z"; "b"; "_c" ]
let in_order parts = List.map snd (List.sort (fun (a, _) (b, _) -> String.compare a b) parts)
let weights state names = List.map (fun name -> (name, one state [ 1.; 2.; 0.5; 0. ])) names

let%prop "$rankFusion adds up the places" = fun (seed : int) ->
  let state = Random.State.make [| seed |] in
  let docs = docs state and names = names state in
  let weights = weights state names in
  let pipeline name =
    let field = one state [ "a"; "b"; "_id" ] in
    let sort () = d [ ("$sort", d [ (field, i (one state [ 1; -1 ])) ]) ] in
    (name, field, some state 0.5 (fun () -> selecting state) @ [ sort () ] @ some state 0.6 (limiting state))
  in
  let pipelines = List.map pipeline names in
  let part (name, field, stages) = (name, List.map (fun (id, v) -> (id, v *. List.assoc name weights)) (places field (run stages docs))) in
  let input = d [ ("pipelines", d (List.map (fun (name, _, stages) -> (name, l stages)) pipelines)) ] in
  let combination = d [ ("weights", d (List.map (fun (name, w) -> (name, Bson.Float w)) weights)) ] in
  let got = run [ d [ ("$rankFusion", d [ ("input", input); ("combination", combination) ]) ]; see ] docs in
  agree "ranks" (together (in_order (List.map part pipelines))) got;
  true

let%prop "$scoreFusion adds up the scores" = fun (seed : int) ->
  let state = Random.State.make [| seed |] in
  let docs = docs state and names = names state and how = one state [ "none"; "sigmoid"; "minMaxScaler" ] in
  let weights = weights state names in
  let score () =
    let e = d [ ("$ifNull", l [ s (one state [ "$a"; "$b"; "$_id" ]); i 0 ]) ] in
    d [ ("$score", d [ ("score", e); ("normalization", s (one state [ "none"; "sigmoid"; "minMaxScaler" ])); ("weight", Float (one state [ 1.; 0.5 ])) ]) ]
  in
  let best_first = d [ ("$sort", d [ ("s", meta "score"); ("_id", i 1) ]) ] in
  let pipeline name = (name, some state 0.5 (fun () -> selecting state) @ [ score () ] @ if maybe state 0.5 then best_first :: [ limiting state () ] else []) in
  let pipelines = List.map pipeline names in
  let part (name, stages) =
    let found = List.map (fun doc -> (Option.get (Bson.get doc "_id"), number (Bson.get doc "s"))) (run (stages @ [ see ]) docs) in
    (name, normal how (List.assoc name weights) found)
  in
  let input = d [ ("pipelines", d (List.map (fun (name, stages) -> (name, l stages)) pipelines)); ("normalization", s how) ] in
  let combination = d [ ("weights", d (List.map (fun (name, w) -> (name, Bson.Float w)) weights)) ] in
  let got = run [ d [ ("$scoreFusion", d [ ("input", input); ("combination", combination) ]) ]; see ] docs in
  let many = float_of_int (List.length names) in
  let average = List.map (fun (id, v) -> (id, v /. many)) in
  agree ("scores, " ^ how) (together (List.map average (in_order (List.map part pipelines)))) got;
  true

(* ---- beside a document ---------------------------------------------------------------------------------------- *)

let rec is_clean : Bson.t -> bool = function
  | Document fields -> List.for_all (fun (name, v) -> name <> Query.Scored.field && is_clean v) fields
  | Array l -> List.for_all is_clean l
  | _ -> true

(* Stages of all kinds, some of which give a score and some of which ask for one. *)
let rec stages state depth =
  let score () = d [ ("$score", d [ ("score", d [ ("$ifNull", l [ s "$a"; i 1 ]) ]); ("scoreDetails", Bool (maybe state 0.5)) ]) ] in
  let fusion () =
    let by field up = d [ ("$sort", d [ (field, i up) ]) ] in
    let pipelines = d [ ("x", l [ by "a" 1 ]); ("y", l [ by "b" (-1); d [ ("$limit", i 5) ] ]) ] in
    d [ ("$rankFusion", d [ ("input", d [ ("pipelines", pipelines) ]) ]) ]
  in
  let within () = l (stages state (depth + 1)) in
  let ask () = d [ ("$set", d [ ("m", meta "score") ]) ] in
  let stage () =
    match below state (if depth > 1 then 12 else 16) with
    | 0 -> score ()
    | 1 -> ask ()
    | 2 -> d [ ("$replaceWith", d [ ("_id", s "$_id"); ("a", s "$a"); ("r", s "$$ROOT") ]) ]
    | 3 -> d [ ("$group", d [ ("_id", s "$a"); ("all", d [ ("$push", s "$$ROOT") ]); ("best", d [ ("$max", s "$$CURRENT") ]) ]) ]
    | 4 -> d [ ("$redact", s "$$KEEP") ]
    | 5 -> d [ ("$sort", d [ ("s", meta "score"); ("a", i 1) ]) ]
    | 6 -> d [ ("$limit", i (1 + below state 9)) ]
    | 7 -> d [ ("$setWindowFields", d [ ("sortBy", d [ ("a", i 1) ]); ("output", d [ ("w", d [ ("$push", s "$$ROOT") ]) ]) ]) ]
    | 8 -> d [ ("$project", d [ ("a", i 1); ("f", d [ ("$objectToArray", s "$$ROOT") ]) ]) ]
    | 9 -> selecting state
    | 10 -> d [ ("$bucketAuto", d [ ("groupBy", s "$a"); ("buckets", i 3); ("output", d [ ("all", d [ ("$push", s "$$ROOT") ]) ]) ]) ]
    | 11 -> d [ ("$match", d [ ("$expr", d [ ("$ne", l [ s "$$ROOT"; i 5 ]) ]) ]) ]
    | 12 -> d [ ("$facet", d [ ("x", within ()); ("y", within ()) ]) ]
    | 13 -> d [ ("$unionWith", d [ ("coll", s "others"); ("pipeline", within ()) ]) ]
    | 14 -> d [ ("$lookup", d [ ("from", s "others"); ("as", s "j"); ("let", d [ ("r", s "$$ROOT") ]); ("pipeline", within ()) ]) ]
    | _ -> d [ ("$graphLookup", d [ ("from", s "others"); ("as", s "g"); ("startWith", s "$a"); ("connectFromField", s "a"); ("connectToField", s "b") ]) ]
  in
  some state 0.3 (fun () -> if maybe state 0.5 then score () else fusion ()) @ List.init (below state 5) (fun _ -> stage ())

let%test_unit "nobody sees what lies beside a document" =
  let ran = ref 0 in
  for seed = 1 to 4000 do
    let state = Random.State.make [| seed |] in
    let docs = docs state and host = Aggregate.among (fun _ -> List.to_seq (docs state)) and stages = stages state 0 in
    match run ~host stages docs with
    | exception Query.Refused.Refused _ -> ()
    | found ->
      incr ran;
      if not (List.for_all is_clean found) then check (Bson.to_string (l stages)) false
  done;
  check (Printf.sprintf "%d ran" !ran) (!ran > 1000)
