(* A condition goes before the stages that leave alone what it reads, so that fewer documents come to them and an index can be of use. No answer changes by that. *)
open Hunt_unit
open Burrow_core
open Query

let json = Ejson.of_string
let match_ condition = Bson.doc [ ("$match", condition) ]

(* what is asked of the collection itself *)
let asked stages condition = (fst (Aggregate.split (Aggregate.compile (List.map json stages @ [ match_ (json condition) ])))).selector

let%test_unit "what goes before a stage, and what does not" =
  let is how expected condition stages =
    check_eq (String.concat " " (condition :: how :: stages)) ~show:Bson.to_string ~expected:(json expected) ~got:(asked stages condition)
  in
  let goes condition = is "before" condition condition and waits condition = is "behind" "{}" condition in
  let made = [ {|{"$set": {"o.q": {"$abs": "$a"}}}|} ] and deeper = [ {|{"$set": {"o.q.r": {"$abs": "$a"}}}|} ] in
  (* above the place of a change, at it, and below it *)
  List.iter (fun condition -> waits condition made; waits condition deeper)
    [ {|{"o": 1}|}; {|{"o.q": 1}|}; {|{"o.q.r": 1}|}; {|{"o.q.r.s": 1}|}; {|{"o": {"$elemMatch": {"t": 1}}}|}; {|{"$expr": {"$eq": ["$o", 1]}}|}; {|{"$expr": {"$isArray": "$o"}}|};
      {|{"o.": 1}|} ];
  (* beside it *)
  List.iter (fun condition -> goes condition made; goes condition deeper)
    [ {|{"o.t": 1}|}; {|{"o.qq": 1}|}; {|{"o.t.q": {"$gt": 1}}|}; {|{"a": 1}|}; {|{"oo": null}|}; {|{"o.t": {"$exists": false}}|}; {|{"o.t": {"$ne": 1}}|}; {|{"$expr": {"$gt": ["$o.t", 1]}}|};
      {|{"$or": [{"o.t": 1}, {"a": null}]}|} ];
  goes {|{"o.q.s": 1}|} deeper;
  waits {|{"o.q.s": 1}|} made;
  (* who asks for nothing finds it in a document that was none, and a number can be that of an element *)
  List.iter (fun condition -> waits condition made)
    [ {|{"o.t": null}|}; {|{"o.t": {"$ne": null}}|}; {|{"o.t": {"$in": [1, null]}}|}; {|{"o.t": {"$lte": null}}|}; {|{"o.0.t": 1}|}; {|{"$nor": [{"o.t": 1}, {"o.t": null}]}|} ];
  (* where nothing is made in it, it is what it was *)
  let hidden = [ {|{"$unset": "o.q"}|} ] in
  List.iter (fun condition -> goes condition hidden)
    [ {|{"o.t": 1}|}; {|{"o.t": null}|}; {|{"o.t": {"$ne": null}}|}; {|{"o": {"$exists": true}}|}; {|{"o": {"$size": 2}}|}; {|{"$expr": {"$isArray": "$o"}}|} ];
  List.iter (fun condition -> waits condition hidden) [ {|{"o.q": 1}|}; {|{"o.q": null}|}; {|{"o": {"t": 1}}|}; {|{"o.0.t": 1}|}; {|{"o": null}|} ];
  List.iter (fun parent -> waits {|{"o.t": 1}|} [ parent ])
    [ {|{"$unset": "o"}|}; {|{"$set": {"o": "$a"}}|}; {|{"$project": {"a": 1}}|}; {|{"$project": {"o.q": 1}}|}; {|{"$project": {"o": {"t": "$a"}}}|}; {|{"$replaceRoot": {"newRoot": "$o"}}|} ];
  goes {|{"o.t": 1}|} [ {|{"$project": {"o.t": 1, "o.q": "$a"}}|} ];
  goes {|{"o.t": 1}|} [ {|{"$project": {"o": 1, "p": "$o.q"}}|} ];
  goes {|{"_id.t": 1}|} [ {|{"$project": {"o.t": 1}}|} ];
  let apart = [ {|{"$unwind": "$o.l"}|} ] and numbered = [ {|{"$unwind": {"path": "$o.l", "includeArrayIndex": "o.n"}}|} ] in
  goes {|{"o.t": 1}|} apart;
  waits {|{"o.l": 1}|} apart;
  waits {|{"o.l.t": 1}|} apart;
  waits {|{"o": {"$type": "object"}}|} apart;
  waits {|{"o.t": 1}|} numbered;
  waits {|{"o.t": 1}|} [ {|{"$lookup": {"from": "others", "localField": "a", "foreignField": "a", "as": "o.found"}}|} ];
  (* before all of them, or as far as it can *)
  goes {|{"o.t": 1}|} (made @ apart @ hidden);
  waits {|{"o.t": 1}|} ({|{"$set": {"o.t": 1}}|} :: made)

(* ---- by chance --------------------------------------------------------------------------------------------- *)

let pick l = List.nth l (Random.int (List.length l))

let rec value depth : Bson.t =
  match Random.int (if depth = 0 then 5 else 10) with
  | 0 -> Null
  | 1 -> Int 1
  | 2 -> Int (Random.int 4)
  | 3 -> Bson.str "x"
  | 4 -> Float 1.
  | 5 | 6 -> Array (List.init (Random.int 4) (fun _ -> value (depth - 1)))
  | _ -> inside (depth - 1)

and inside depth = Bson.Document (List.filter_map (fun name -> if Random.int 3 = 0 then None else Some (name, value depth)) [ "t"; "q"; "0"; "r"; "l" ])

let document k = Bson.doc ([ ("_id", Bson.Int k); ("a", value 1) ] @ if Random.int 9 = 0 then [] else [ ("o", value 3) ])
let path () = pick [ "o"; "o.t"; "o.t"; "o.t.q"; "o.q"; "o.q.r"; "o.q.t"; "o.0"; "o.0.t"; "o.t.0"; "o.l"; "o.l.t"; "a"; "a.t"; "_id" ]

let stage () =
  let changed () = pick [ "o.q"; "o.q"; "o.q.r"; "o.0"; "o.t"; "o"; "a.q" ] in
  match Random.int 9 with
  | 0 | 1 -> Bson.doc [ ("$set", Bson.doc [ (changed (), pick [ Bson.str "$a"; Int 1; Bson.str "$o.t"; Bson.doc [ ("$type", Bson.str "$o") ] ]) ]) ]
  | 2 -> Bson.doc [ ("$unset", Bson.str (changed ())) ]
  | 3 -> Bson.doc [ ("$project", Bson.doc [ (changed (), Bson.Int 0) ]) ]
  | 4 -> Bson.doc [ ("$project", Bson.doc [ ("o.t", Bson.Int 1); ("o.q", pick [ Bson.str "$a"; Int 1 ]) ]) ]
  | 5 -> Bson.doc [ ("$project", Bson.doc [ (changed (), Bson.Int 1) ]) ]
  | 6 -> Bson.doc [ ("$unwind", Bson.str (pick [ "$o.l"; "$o"; "$o.q.l"; "$a" ])) ]
  | 7 ->
    let index = if Random.bool () then [ ("includeArrayIndex", Bson.str (pick [ "o.n"; "n"; "a.n" ])) ] else [] in
    Bson.doc [ ("$unwind", Bson.doc ([ ("path", Bson.str (pick [ "$o.l"; "$o.t"; "$a" ])); ("preserveNullAndEmptyArrays", Bson.bool true) ] @ index)) ]
  | _ ->
    let at = pick [ "o.t"; "o.l"; "a" ] in
    Bson.doc [ ("$lookup", Bson.doc [ ("from", Bson.str "others"); ("localField", Bson.str at); ("foreignField", Bson.str "k"); ("as", Bson.str (pick [ "o.q"; "a"; "o" ])) ]) ]

(* one $sort at most, since of two only the last counts *)
let rec stages n =
  if n > 0 then stage () :: stages (n - 1)
  else if Random.bool () then []
  else Bson.doc [ ("$sort", Bson.doc [ (pick [ "o.t"; "o.l"; "o.q.t"; "o"; "a"; "_id" ], Bson.Int (pick [ 1; -1 ])) ]) ] :: List.init (Random.int 2) (fun _ -> stage ())

let rec condition depth =
  let scalar () : Bson.t = pick [ Bson.Null; Int 1; Int 2; Bson.str "x"; Int 1 ] in
  match Random.int (if depth = 0 then 10 else 13) with
  | 0 | 1 | 2 -> Bson.doc [ (path (), scalar ()) ]
  | 3 -> Bson.doc [ (path (), Bson.doc [ (pick [ "$gt"; "$lte"; "$ne"; "$gte" ], scalar ()) ]) ]
  | 4 -> Bson.doc [ (path (), Bson.doc [ ("$exists", Bson.bool (Random.bool ())) ]) ]
  | 5 -> Bson.doc [ (path (), Bson.doc [ (pick [ "$in"; "$nin" ], Bson.array [ scalar (); scalar () ]) ]) ]
  | 6 -> Bson.doc [ (path (), Bson.doc [ pick [ ("$size", Bson.Int 1); ("$type", Bson.str (pick [ "object"; "array"; "int"; "null" ])); ("$elemMatch", Bson.doc [ ("t", scalar ()) ]) ] ]) ]
  | 7 -> Bson.doc [ (path (), Bson.doc [ ("$not", Bson.doc [ ("$gt", scalar ()) ]) ]) ]
  | 8 | 9 ->
    let at = Bson.str ("$" ^ path ()) in
    let of_it = pick [ at; Bson.doc [ ("$type", at) ]; Bson.doc [ ("$ifNull", Bson.array [ at; Int 1 ]) ] ] in
    Bson.doc [ ("$expr", Bson.doc [ (pick [ "$eq"; "$gt"; "$ne" ], Bson.array [ of_it; pick [ Bson.Int 1; Bson.str "missing"; Bson.array []; Null ] ]) ]) ]
  | _ -> Bson.doc [ (pick [ "$and"; "$or"; "$nor" ], Bson.array (List.init (1 + Random.int 2) (fun _ -> condition (depth - 1)))) ]

let%test_unit "whatever goes before whatever, the answer stays" =
  Random.init 5;
  let gone = ref 0 and found = ref 0 and others = List.init 4 (fun k -> Bson.doc [ ("_id", Bson.Int k); ("k", value 1) ]) in
  let host = Aggregate.among (fun _ -> List.to_seq others) in
  for _ = 1 to 6000 do
    let docs = List.init 12 document and stages = stages (1 + Random.int 2) @ [ match_ (condition 2) ] in
    let run stages docs = Aggregate.run ~host (Aggregate.compile stages) (List.to_seq docs) in
    (* One alone has nothing to go before. Where one fails, that can be for a document that nobody wants. *)
    match List.fold_left (fun docs stage -> run [ stage ] docs) docs stages with
    | exception Refused.Refused _ -> ()
    | expected ->
      let got = run stages docs in
      if (fst (Aggregate.split (Aggregate.compile stages))).selector <> Bson.Document [] then incr gone;
      if expected <> [] then incr found;
      check_eq (String.concat ", " (List.map Bson.to_string stages) ^ " of " ^ String.concat "\n" (List.map Bson.to_string docs))
        ~show:(fun docs -> String.concat "\n" (List.map Bson.to_string docs)) ~equal:(List.equal Bson.same) ~expected ~got
  done;
  check (Printf.sprintf "%d of them went before, and %d found something" !gone !found) (!gone > 2000 && !found > 2000)
