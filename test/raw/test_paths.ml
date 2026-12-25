(* Of a document only what some paths ask for: the C that reads it against what Path.tree means, and that this is enough for all who say which paths they
   need. *)
open Support
open Query

(* what C reads itself, or null *)
external in_c : string array -> int -> int -> int -> Path.tree -> Bson.t = "burrow_raw_decode"
external at_the_end : Raw.t list -> int -> Raw.t list = "burrow_test_at_the_end"

let pick = Random_bson.pick
let names = [ "a"; "b"; "c"; "k"; "0"; "1"; "seven77"; "eighty88"; "a name that is longer than eight"; "sortBy" ]
let path () = String.concat "." (List.init (1 + Random.int 3) (fun _ -> pick names))

(* ---- what is read ------------------------------------------------------------------------------------------------------------ *)

let rec at name : Path.tree -> Path.tree option = function
  | Part p -> if p.name = name then Some p.inside else at name p.others
  | Nothing | All -> None

let rec names_of : Path.tree -> string list = function Part p -> p.name :: names_of p.others | Nothing | All -> []

let rec pruned (tree : Path.tree) (v : Bson.t) : Bson.t =
  match (tree, v) with
  | All, _ -> v
  | _, Document fields ->
    (* until every name has come: some come twice before that *)
    let rec go left = function
      | (name, v) :: rest when left <> [] -> (
        match at name tree with Some inside -> (name, pruned inside v) :: go (List.filter (( <> ) name) left) rest | None -> go left rest)
      | _ -> []
    in
    Document (go (names_of tree) fields)
  | _, Array l -> Array (List.map (fun v -> match ((v : Bson.t), tree) with (Document _ | Array _), Part _ -> pruned tree v | _ -> Null) l)
  | _ -> v

let some_paths () = List.init (Random.int 5) (fun _ -> if Random.int 5 = 0 then Path.kind_of (path ()) else path ())

(* encoded documents that end where nobody may read *)
let with_bytes docs f =
  with_table (fun txn table ->
      List.iteri (fun n doc -> L.put txn table (key n) doc) docs;
      f (List.rev (at_the_end (all txn table ()) 0)))

let with_documents docs = with_bytes (List.map Codec.encode docs)

let%test_unit "C reads what the paths ask for, and nothing else" =
  Random.init 21;
  with_documents (List.init 500 (fun _ -> Random_bson.document 4)) (fun raws ->
      let whole = List.map Raw.decode raws and given_up = ref 0 in
      for _ = 1 to 300 do
        let paths = some_paths () in
        let tree = Path.tree paths and part = Raw.decode ~only:paths in
        let one (raw : Raw.t) whole =
          let expected = pruned tree whole and what = String.concat " " (List.map String.escaped paths) in
          match in_c Raw.names raw.at raw.size 3 tree with
          | Null -> incr given_up; same what ~expected:(Codec.decode_fields (Path.tops paths) (Raw.document raw)) ~got:(part raw)
          | got -> same what ~expected ~got; same what ~expected ~got:(part raw)
        in
        List.iter2 one raws whole
      done;
      check (Printf.sprintf "nearly always: not %d times" !given_up) (!given_up * 50 < 500 * 300))

let%test_unit "what a DBPointer has is found, also in an array" =
  let one = By_hand.pointer "b" in
  let docs = By_hand.[ document [ one "a" ]; document [ array [ of_value (Int 1); one ] "a" ]; document [ array [ array [ one ] ] "a" ] ] in
  let ask raw path = same path ~expected:(Codec.decode_fields [ "a" ] (Raw.document raw)) ~got:(Raw.decode ~only:[ path ] raw) in
  with_bytes docs (List.iter (fun raw -> List.iter (ask raw) [ "a"; "a.$id"; "a.b.$ref" ]))

let%test_unit "each value is what Codec makes of it, and C makes nearly all" =
  Random.init 22;
  let given_up = ref 0 in
  let one doc (raw : Raw.t) =
    let expected = Codec.decode doc in
    same "whole" ~expected ~got:(Raw.decode raw);
    match in_c Raw.names raw.at raw.size 3 All with Null -> incr given_up | got -> same "by C" ~expected ~got
  in
  let pattern () : Bson.t = Regex { pattern = pick [ ""; "^a"; "K\195\182ln"; String.make (Random.int 2100) 'p' ]; options = pick [ ""; "i"; "imsx" ] } in
  (* any sixteen bytes, most of them of numbers that are not too far from 1 *)
  let decimal () =
    let near = Random.bool () in
    let digit k = if near && k > 5 && k < 14 then 0 else if near && k = 14 then pick [ 0x30; 0x3c; 0x3e; 0x40; 0x42 ] else if near && k = 15 then pick [ 0x30; 0xb0 ] else Random.int 256 in
    "\x18\000\000\000\x13a\000" ^ String.init 16 (fun k -> Char.chr (digit k)) ^ "\000"
  in
  let any n = match n mod 4 with 0 -> decimal () | 1 -> Codec.encode (d [ ("a", pattern ()); ("l", Bson.Array [ pattern (); pattern () ]) ]) | _ -> Codec.encode (Random_bson.document 4) in
  let docs = List.init 8000 any in
  with_bytes docs (fun raws -> List.iter2 one docs raws);
  check (Printf.sprintf "not %d of them" !given_up) (!given_up < 800)

(* ---- that it is enough ---------------------------------------------------------------------------------------------------------- *)

let s x = Bson.String x
let field () = s ("$" ^ path ())
let one () = Bson.Int (pick [ 1; -1 ])

let rec expression ?(vars = []) depth : Bson.t =
  let e () = expression ~vars (depth - 1) and below names = expression ~vars:(names @ vars) (depth - 1) in
  let var () = if vars = [] then field () else s ("$$" ^ pick vars ^ if Random.bool () then "." ^ path () else "") in
  match if depth = 0 then Random.int 6 else Random.int 38 with
  | 0 | 1 | 2 -> field ()
  | 3 | 4 -> var ()
  | 5 -> pick [ Bson.Int 1; Float 2.5; Null; d [ ("$literal", s "$a") ]; s "$$ROOT"; s ("$$CURRENT." ^ path ()); s "$$REMOVE" ]
  | 6 | 7 -> d [ (pick [ "$size"; "$type"; "$isArray"; "$isNumber" ], pick [ field (); Bson.Array [ field () ]; var (); e () ]) ]
  | 8 | 9 -> d [ (pick [ "$first"; "$last"; "$reverseArray"; "$sum"; "$max"; "$bsonSize"; "$objectToArray"; "$arrayToObject"; "$allElementsTrue" ], e ()) ]
  | 10 | 11 | 12 -> d [ ("$map", d [ ("input", e ()); ("as", s "v"); ("in", below [ "v" ]) ]) ]
  | 13 -> d [ ("$map", d [ ("input", e ()); ("in", below [ "this" ]) ]) ]
  | 14 | 15 -> d [ ("$filter", d [ ("input", e ()); ("as", s "w"); ("cond", below [ "w" ]) ]) ]
  | 16 -> d [ ("$reduce", d [ ("input", e ()); ("initialValue", e ()); ("in", below [ "this"; "value" ]) ]) ]
  | 17 | 18 -> d [ ("$let", d [ ("vars", d [ ("u", e ()); ("v", e ()) ]); ("in", below [ "u"; "v" ]) ]) ]
  | 30 -> d [ ("$map", d [ ("input", e ()); ("as", s "CURRENT"); ("in", e ()) ]) ]
  | 31 -> d [ ("$let", d [ ("vars", d [ ("CURRENT", e ()) ]); ("in", e ()) ]) ]
  | 32 -> d [ ("$reduce", d [ ("input", e ()); ("as", s "v"); ("valueAs", s "u"); ("initialValue", e ()); ("in", below [ "v"; "u" ]) ]) ]
  | 33 -> d [ (pick [ "$top"; "$bottom" ], d [ ("input", e ()); ("sortBy", d [ (path (), one ()) ]) ]) ]
  | 34 -> d [ (pick [ "$topN"; "$bottomN"; "$firstN"; "$lastN" ], d ([ ("input", e ()); ("n", Bson.Int (1 + Random.int 2)) ] @ if Random.bool () then [ ("sortBy", d [ (path (), one ()) ]) ] else [])) ]
  | 35 -> d [ (pick [ "$eq"; "$ne"; "$gt"; "$lte"; "$cmp" ], Array (pick [ Fun.id; List.rev ] [ e (); pick [ Bson.Null; Array [] ] ])) ]
  | 36 -> d [ (pick [ "$and"; "$or"; "$not" ], Array [ e () ]) ]
  | 37 -> d [ ("$getField", pick [ s (pick names); d [ ("$literal", s "a.b") ]; e () ]) ]
  | 19 -> d [ ("$arrayElemAt", Array [ e (); Int (Random.int 3 - 1) ]) ]
  | 20 -> d [ ("$slice", Array [ e (); Int (1 + Random.int 2) ]) ]
  | 21 -> d [ ("$ifNull", Array [ e (); e () ]) ]
  | 22 -> d [ ("$cond", Array [ e (); e (); e () ]) ]
  | 23 -> d [ ("$mergeObjects", Array [ e (); e () ]) ]
  | 24 -> d [ (pick [ "$getField"; "$unsetField" ], d [ ("field", s (pick names)); ("input", e ()) ]) ]
  (* names that mean something to an operator, but not here *)
  | 25 -> d [ (pick ([ "input"; "in"; "cond"; "output"; "window" ] @ names), e ()); (pick [ "z"; "sortBy" ], pick [ e (); d [ (path (), e ()) ] ]) ]
  | 26 -> d [ (pick [ "$eq"; "$gt"; "$concatArrays"; "$setUnion"; "$in" ], Array [ e (); e () ]) ]
  | 27 -> d [ ("$sortArray", d [ ("input", e ()); ("sortBy", d [ (path (), Bson.Int 1) ]) ]) ]
  | 28 -> d [ ("$zip", d [ ("inputs", Array [ e (); e () ]) ]) ]
  | _ -> d [ ("$switch", d [ ("branches", Array [ d [ ("case", e ()); ("then", e ()) ] ]); ("default", e ()) ]) ]

let e () = expression (Random.int 4)
let fold () =
  if Random.int 5 > 0 then (pick [ "$sum"; "$push"; "$first"; "$last"; "$max"; "$addToSet"; "$avg"; "$mergeObjects" ], e ())
  else (pick [ "$top"; "$bottom" ], d [ ("sortBy", d [ (path (), one ()) ]); ("output", e ()) ])

let stage () : Bson.t =
  let one = Bson.Int 1 in
  let some f = d (List.init (1 + Random.int 3) (fun _ -> f ())) in
  let name, spec =
    match Random.int 24 with
    | 0 | 1 -> ("$match", Random_bson.selector 1)
    | 2 | 3 | 4 -> ("$project", some (fun () -> (path (), if Random.bool () then one else e ())))
    | 5 -> ("$project", some (fun () -> (path (), Bson.Int 0)))
    | 6 | 7 | 8 -> (pick [ "$addFields"; "$set" ], some (fun () -> (path (), e ())))
    | 9 -> ("$unset", s (path ()))
    | 10 | 11 | 12 -> ("$unwind", field ())
    | 13 -> ("$unwind", d [ ("path", field ()); ("includeArrayIndex", s (path ())); ("preserveNullAndEmptyArrays", Bool (Random.bool ())) ])
    | 14 | 15 -> ("$group", d [ ("_id", e ()); (pick [ "a"; "sortBy" ], d [ fold () ]); ("b", d [ fold () ]) ])
    | 16 -> ("$sort", some (fun () -> (path (), pick [ one; Bson.Int (-1) ])))
    | 17 -> ("$replaceRoot", d [ ("newRoot", d [ ("$ifNull", Bson.Array [ e (); d [ ("a", e ()) ] ]) ]) ])
    | 18 -> ("$sortByCount", e ())
    | 19 -> ("$setWindowFields", d [ ("partitionBy", e ()); ("sortBy", d [ (path (), one) ]); ("output", d [ (path (), d (fold () :: pick [ []; [ ("window", d [ ("documents", Bson.Array [ s "unbounded"; s "current" ]) ]) ] ])) ]) ])
    | 20 -> ("$redact", d [ ("$cond", Bson.Array [ e (); s "$$KEEP"; pick [ s "$$DESCEND"; s "$$PRUNE" ] ]) ])
    | 21 -> ("$fill", d [ ("sortBy", d [ (path (), one) ]); ("output", d [ (path (), d [ ("method", s "locf") ]) ]) ])
    | 22 -> ("$facet", d [ ("a", Bson.Array [ d [ ("$group", d [ ("_id", e ()) ]) ] ]); ("b", Bson.Array [ d [ ("$sort", d [ (path (), one) ]) ]; d [ ("$limit", one) ] ]) ])
    | _ -> (pick [ "$limit"; "$skip" ], one)
  in
  d [ (name, spec) ]

(* If several things are wrong, which one is told first depends on what else there is. *)
let answer f = match f () with docs -> Some docs | exception Refused.Refused _ -> None
let said = function Some docs -> String.concat " " (List.map show docs) | None -> "nothing, for it is refused"

(* The first of several fields with the same name counts wherever a value is looked for, but all of them are shown. *)
let rec each_once (v : Bson.t) : Bson.t =
  match v with
  | Document fields ->
    let add kept (name, v) = if List.mem_assoc name kept then kept else (name, each_once v) :: kept in
    Document (List.rev (List.fold_left add [] fields))
  | Array l -> Array (List.map each_once l)
  | v -> v

(* Asks some of the documents as they are, and what is left of these: how often that was less than all, and nothing was refused. *)
let enough ~times ?(at_once = 200) ?(of_ = 3) ~docs make =
  let counted = ref 0 in
  with_documents docs (fun raws ->
      let raws = Array.of_list raws in
      let whole = Array.map Raw.decode raws in
      for _ = 1 to times do
        match make () with
        | exception Refused.Refused _ | _, None, _ -> ()
        | what, (Some reads as only), ask ->
          let from = Random.int (Array.length raws - at_once + 1) in
          let expected = answer (fun () -> ask (Array.to_list (Array.sub whole from at_once))) in
          let got = answer (fun () -> ask (List.map (Raw.decode ?only) (Array.to_list (Array.sub raws from at_once)))) in
          (match expected with Some (_ :: _) -> incr counted | _ -> ());
          if said got <> said expected then
            fail (Printf.sprintf "%s, which reads %s: %s, not %s" (show what) (String.concat " " (List.map String.escaped reads)) (said got) (said expected))
      done);
  check (Printf.sprintf "only %d of %d" !counted times) (!counted * of_ > times)

let any n = List.init n (fun _ -> Random_bson.document 4)

let%test_unit "for a selector" =
  Random.init 23;
  enough ~times:3000 ~docs:(any 200) (fun () ->
      let selector = Random_bson.selector 2 in
      let m = Matcher.compile ~vars:(vars (if Random.int 4 = 0 then pick collations else None)) selector in
      (selector, Matcher.paths m, List.filter_map (fun doc -> if Matcher.matches m doc then Some (Bson.Int 1) else Some Null)))

let%test_unit "for a sort" =
  Random.init 24;
  enough ~times:3000 ~docs:(any 200) (fun () ->
      let order = d (List.init (1 + Random.int 2) (fun _ -> (path (), Bson.Int (pick [ 1; -1 ])))) in
      let sorter = Sorter.compile order in
      (order, Some (List.map fst (Sorter.fields sorter)), List.map (fun doc -> Bson.Array (Sorter.key sorter doc))))

let%test_unit "for the entries of an index" =
  Random.init 25;
  enough ~times:3000 ~docs:(any 200) (fun () ->
      let keys = d (List.init (1 + Random.int 2) (fun _ -> ((match Random.int 5 with 0 -> path () ^ ".$**" | _ -> path ()), Bson.Int (pick [ 1; -1 ])))) in
      let partial = if Random.int 3 = 0 then Some (d [ (path (), d [ ("$gt", Random_bson.number ()) ]) ]) else None in
      let spec = Key.spec ~name:"i" ?partial keys in
      let one doc = Bson.Array (List.map (fun values -> Bson.Array values) (Key.rows spec doc)) in
      (keys, Key.reads spec, List.map one))

let%test_unit "for an expression" =
  Random.init 28;
  enough ~times:40_000 ~at_once:4 ~of_:4 ~docs:(any 200) (fun () ->
      let e = e () in
      let compiled = Expr.compile e in
      let value doc = match Expr.run compiled doc with v when v == Expr.missing -> s "missing" | v -> v in
      (e, Expr.paths e, List.map value))

(* one of the columns of a calculation *)
let column stages asked =
  let n = Random.int (Array.length asked.Calculation.fields + Option.fold ~none:0 ~some:(fun ((f : Formula.t), _) -> Array.length f.results) asked.computed) in
  let column = Calculation.column asked n in
  let value doc = match column.value [] doc with v when v == Expr.missing -> s "missing" | v -> v in
  (Bson.Array (stages @ [ Bson.Int n ]), column.reads, List.map value)

let group () =
  let e () = if Random.bool () then field () else e () in
  let id = pick [ e (); d [ ("x", e ()); ("y", e ()) ] ] and fold () = d [ (pick [ "$sum"; "$avg"; "$min"; "$max"; "$first"; "$last" ], e ()) ] in
  d [ ("$group", d [ ("_id", id); ("a", fold ()); ("b", fold ()) ]) ]

let calculation stages = let front, by, _ = Option.get (Aggregate.grouping (Aggregate.compile stages)) in Calculation.of_grouping ~front by

let%test_unit "for what C does not know of a group" =
  Random.init 29;
  enough ~times:6000 ~at_once:20 ~docs:(any 200) (fun () -> let stages = [ group () ] in column stages (Option.get (calculation stages)))

let%test_unit "for what C does not know of a group with stages before it" =
  Random.init 30;
  (* C knows these, and only then it asks about the others *)
  let e () =
    match Random.int 4 with
    | 0 -> d [ ("x", field ()); (pick names, field ()) ]
    | 1 -> d [ ("$ifNull", Bson.Array [ field (); field () ]) ]
    | 2 -> d [ ("$type", field ()) ]
    | _ -> field ()
  in
  let front () =
    match Random.int 5 with
    | 0 -> d [ ("$set", d [ (path (), e ()) ]) ]
    | 1 -> d [ ("$project", d [ (path (), e ()); (path (), Int 1) ]) ]
    | 2 -> d [ ("$unset", s (path ())) ]
    | 3 -> d [ ("$replaceWith", d [ ("$ifNull", Bson.Array [ field (); d [ (pick names, e ()) ] ]) ]) ]
    | _ -> d [ ("$match", d [ ("$expr", e ()) ]) ]
  in
  enough ~times:6000 ~at_once:20 ~docs:(List.map each_once (any 200)) (fun () ->
      let stages = List.init (1 + Random.int 2) (fun _ -> front ()) @ [ group () ] in
      match calculation stages with Some asked -> column stages asked | None -> (Null, None, Fun.id))

let%test_unit "for a projection" =
  Random.init 26;
  let rec one () : string * Bson.t =
    match Random.int 8 with
    | 0 -> (path (), d [ ("$slice", Bson.Int (pick [ -2; 1; 2 ])) ])
    | 1 -> (pick names, d [ ("$elemMatch", Random_bson.selector 1) ])
    | 2 | 3 -> (path (), e ())
    | 4 -> (path (), d (List.init (1 + Random.int 2) (fun _ -> one ())))
    | _ -> (path (), Bson.Int 1)
  in
  enough ~times:3000 ~docs:(List.map each_once (any 200)) (fun () ->
      let fields = d (List.init (1 + Random.int 3) (fun _ -> one ())) in
      let q = Observer.query (Backend.query ~fields ()) in
      (fields, Projection.paths q.projection, List.map (Observer.project q)))

let%test_unit "for a pipeline" =
  Random.init 27;
  let docs = List.mapi (fun n doc -> d (("_id", Bson.Int n) :: Bson.fields (each_once doc))) (any 200) in
  enough ~times:40_000 ~at_once:4 ~of_:10 ~docs (fun () ->
      let stages = List.init (1 + Random.int 4) (fun _ -> stage ()) in
      let pipeline = Aggregate.compile stages in
      (Bson.Array stages, Aggregate.paths pipeline, fun docs -> Aggregate.run pipeline (List.to_seq docs)))
