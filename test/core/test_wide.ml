(* More fields, values and conditions than are gone through one by one: the answers are those of a few. *)
open Hunt_unit
open Burrow_core
open Query

let d = Bson.doc
let i = Bson.int
let l = Bson.array
let name k = Printf.sprintf "f%d" k
let numbers n f = List.init n (fun k -> (name k, f k))
let check_doc what expected got = check_eq what ~show:Bson.to_string ~equal:Bson.same ~expected ~got

(* a few and many, on both sides of where a table is made *)
let sizes = [ 1; 15; 16; 17; 40; 600 ]
let each f = List.iter (fun n -> f n (Printf.sprintf " (%d)" n)) sizes

let%test_unit "an update" =
  let update u doc = Modifier.apply (Modifier.compile (d u)) doc in
  each (fun n what ->
      check_doc ("$inc" ^ what) (d (numbers n (fun k -> i (k + 1)))) (update [ ("$inc", d (List.rev (numbers n (fun _ -> i 1)))) ] (d (numbers n i)));
      check_doc ("$unset" ^ what) (d [ ("z", i 0) ]) (update [ ("$unset", d (numbers n (fun _ -> i 1))) ] (d (numbers n i @ [ ("z", i 0) ])));
      (* what is new comes in the order of its names, and of its numbers *)
      let set = update [ ("$set", d (List.rev (numbers n i))) ] (d [ ("z", i 0) ]) in
      let in_order = List.sort (fun (a, _) (b, _) -> compare (String.length a, a) (String.length b, b)) (numbers n i) in
      check_eq ("$set" ^ what) ~show:string_of_int ~expected:(n + 1) ~got:(List.length (Bson.fields set));
      List.iter (fun (name, v) -> check (name ^ what) (Bson.get set name = Some v)) in_order;
      let few = update [ ("$set", d [ ("b", i 2); ("a", i 1) ]) ] (d []) in
      check_doc "two of them" (d [ ("a", i 1); ("b", i 2) ]) few;
      let nested = update [ ("$set", d (List.map (fun (name, v) -> ("o." ^ name, v)) (numbers n i))) ] (d [ ("o", d [ ("f0", i 7) ]) ]) in
      check ("inside of another" ^ what) (List.length (Bson.fields (Option.get (Bson.get nested "o"))) = n))

let%test_unit "paths that meet are refused, among many as among two" =
  let refused fields = check_raises "refused" (function Refused.Refused (40, _) -> true | _ -> false) (fun () -> Modifier.compile (d [ ("$set", d fields) ])) in
  each (fun n _ ->
      refused (numbers n i @ [ ("f0.x", i 1) ]);
      refused (("f0.x", i 1) :: numbers n i))

let%test_unit "a projection" =
  let project p doc = Projection.apply (Projection.compile (d p)) doc in
  each (fun n what ->
      let doc = d (("_id", i 1) :: numbers (2 * n) i) in
      check_doc ("some" ^ what) (d (("_id", i 1) :: numbers n i)) (project (List.rev (numbers n (fun _ -> i 1))) doc);
      check_doc ("the others" ^ what) (d (("_id", i 1) :: List.init n (fun k -> (name (n + k), i (n + k))))) (project (numbers n (fun _ -> i 0)) doc);
      let made = List.init n (fun k -> ("g" ^ name k, Bson.str ("$" ^ name k))) in
      check_doc ("made" ^ what) (d (("_id", i 1) :: List.init n (fun k -> ("g" ^ name k, i k)))) (project made doc))

let%test_unit "an update of several stages: a field that one takes away and another one sets keeps its place" =
  let stage fields = d [ ("$set", d fields) ] and gone = Bson.str "$$REMOVE" in
  let run stages doc = Modifier.apply (Modifier.compile (l stages)) doc in
  let doc = d [ ("_id", i 1); ("o", d [ ("x", i 1); ("y", i 2) ]); ("l", l [ d [ ("x", i 1); ("y", i 2) ] ]) ] in
  check_doc "taken away inside, and set again" (d [ ("_id", i 1); ("o", d [ ("x", i 5); ("y", i 2) ]); ("l", l [ d [ ("y", i 2) ] ]); ("n", Null) ])
    (run [ stage [ ("o.x", gone); ("l.x", gone) ]; stage [ ("n", d [ ("$ifNull", l [ Bson.str "$o.x"; Null ]) ]) ]; stage [ ("o.x", i 5) ] ] doc);
  check_doc "and not set again" (d [ ("_id", i 1); ("o", d [ ("y", i 2) ]); ("l", l [ d [ ("x", i 1); ("y", i 3) ] ]) ])
    (run [ stage [ ("o.x", gone) ]; stage [ ("l.y", i 3); ("o.z", gone) ]; stage [ ("o.w", gone) ] ] doc)

let%test_unit "values and conditions" =
  let matches q doc = Matcher.matches (Matcher.compile (d q)) doc and update u doc = Modifier.apply (Modifier.compile (d u)) doc in
  each (fun n what ->
      let some = List.init n (fun k -> i (2 * k)) in
      let half = d [ ("l", l (List.filteri (fun k _ -> k mod 2 = 0) some)) ] in
      let added = update [ ("$addToSet", d [ ("l", d [ ("$each", l (some @ some)) ]) ]) ] half in
      let all = Option.get (Bson.get_list added "l") in
      check ("$addToSet" ^ what) (List.sort Bson.compare all = some);
      check_doc ("$pullAll" ^ what) (d [ ("l", l [ Bson.float 1. ]) ])
        (update [ ("$pullAll", d [ ("l", l some) ]) ] (d [ ("l", l (some @ [ Bson.float 1. ] @ List.map (fun v -> Bson.float (Option.get (Bson.as_float v))) some)) ]));
      let either = [ ("$or", l (List.map (fun v -> d [ ("a", v) ]) some)) ] in
      List.iter (fun (v, expected) -> check_eq ("$or" ^ what) ~show:string_of_bool ~expected ~got:(matches either (d [ ("a", v) ])))
        [ (i 0, true); (List.nth some (n - 1), true); (Bson.float 0., true); (i 1, false); (l [ i 3; i 0 ], true); (Null, false) ];
      let conditions doc = [ ("$and", l (List.map (fun (name, v) -> d [ (name, v) ]) doc)) ] in
      check ("all of them hold" ^ what) (matches (conditions (numbers n i)) (d (numbers n i)));
      check ("the last does not" ^ what) (not (matches (conditions (numbers n i)) (d (numbers (n - 1) i))));
      check ("one of them" ^ what) (matches [ ("$or", l (List.map (fun (name, v) -> d [ (name, v) ]) (numbers n i))) ] (d [ (name (n - 1), i (n - 1)) ])))

let%test_unit "objects that are put together" =
  each (fun n what ->
      let merged l = Expr.run (Expr.compile (d [ ("$mergeObjects", Bson.array (List.map (fun o -> d [ ("$literal", o) ]) l)) ])) Null in
      let first = d (numbers n i) in
      check_doc ("in its place" ^ what) (d (("f0", i 9) :: List.tl (numbers n i) @ [ ("z", i 1) ])) (merged [ first; d [ ("z", i 0); ("f0", i 9); ("z", i 1) ] ]);
      check_doc ("many into one" ^ what) (d (("z", i 0) :: numbers n i)) (merged [ d [ ("z", i 0) ]; first ]);
      check_doc ("three" ^ what) (d (numbers n i @ [ ("y", i 1); ("x", i 2) ])) (merged [ first; Null; d [ ("y", i 1) ]; d [ ("x", i 2) ]; first ]))

let () = exit (run ())
