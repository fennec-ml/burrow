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

let%test_unit "names that are changed" =
  let rename names doc = Modifier.apply (Modifier.compile (d [ ("$rename", d (List.map (fun (name, into) -> (name, Bson.str into)) names)) ])) doc in
  let renamed n = List.init n (fun k -> (name k, "g" ^ name k)) in
  let within place = List.map (fun (name, into) -> (place ^ name, place ^ into)) in
  let same what names doc = check_doc what (d (List.sort compare (List.map (fun (name, v) -> ("g" ^ name, v)) doc))) (rename (renamed names) (d doc)) in
  each (fun n what ->
      let doc = numbers n i in
      same ("each" ^ what) (n + 3) doc;
      let inside doc = d [ ("o", d [ ("p", doc) ]) ] in
      check_doc ("inside of others" ^ what) (inside (rename (renamed n) (d doc))) (rename (within "o.p." (renamed n)) (inside (d doc)));
      check_raises ("in an array" ^ what) (function Refused.Refused (2, _) -> true | _ -> false) (fun () ->
          rename (renamed n @ [ ("l.0", "y") ]) (d (doc @ [ ("l", l [ i 1 ]) ]))));
  let n = 20_000 and before = Sys.time () in
  same "very many" n (numbers n i);
  ignore (rename (within "o." (renamed n)) (d [ ("o", d (numbers n i)) ]));
  let whole = d (("_id", i 1) :: numbers n i) in
  let empty = d (("_id", i 1) :: numbers n (fun _ -> Bson.Null)) in
  check_doc "and so is a whole document, with its _id" whole (Modifier.apply (Modifier.compile (d [ ("$set", whole) ])) empty);
  check "are done in a moment" (Sys.time () -. before < 2.)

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

let run_on doc e = Expr.run (Expr.compile e) (d doc)

let%test_unit "a value in a list, that is written down or read from a field" =
  let of_every_kind k : Bson.t =
    match k mod 7 with
    | 0 -> i k
    | 1 -> Float (float_of_int k)
    | 2 -> Bson.str (name k)
    | 3 -> l [ i k ]
    | 4 -> d [ ("a", i k) ]
    | 5 -> Decimal128 (string_of_int k)
    | _ -> Date (Int64.of_int k)
  in
  each (fun n what ->
      let some = l (List.init n of_every_kind) in
      let ask list v = run_on [ ("l", some); ("v", v) ] (d [ ("$in", l [ Bson.str "$v"; list ]) ]) in
      let same v = let written = ask (d [ ("$literal", some) ]) v in check_doc ("$in " ^ Bson.to_string v ^ what) (ask (Bson.str "$l") v) written; written = Bool true in
      check "each of them is" (List.for_all same (List.init n of_every_kind));
      check "whatever kind of number it is" (List.for_all same [ Float 0.; Int64 0L; Decimal128 "0" ]);
      check "nothing else" (not (List.exists same [ Null; i (-1); i 2; l [ i 2 ]; d [ ("b", i 4) ]; Bson.str "" ]));
      check_doc "nor what is not there" (Bool false) (run_on [] (d [ ("$in", l [ Bson.str "$v"; some ]) ])))

let%test_unit "a schema" =
  let holds schema doc = Matcher.matches (Matcher.compile (d [ ("$jsonSchema", d schema) ])) (d doc) in
  let names n = l (List.init n (fun k -> Bson.str (name k))) and number = d [ ("bsonType", Bson.str "int") ] in
  each (fun n what ->
      let whole = numbers n i and short = numbers (n - 1) i and text = (name (n - 1), Bson.str "x") in
      let is said expected schema doc = check_eq (said ^ what) ~show:string_of_bool ~expected ~got:(holds schema doc) in
      is "all are there" true [ ("required", names n) ] (List.rev whole);
      is "one is not" false [ ("required", names n) ] short;
      is "one of a path is not" false [ ("required", l [ Bson.str "f0.a" ]) ] whole;
      let properties = ("properties", d (numbers n (fun _ -> number))) in
      is "each as it should be" true [ properties ] whole;
      is "or not there" true [ properties ] short;
      is "one of them is not" false [ properties ] (short @ [ text ]);
      let no_others = [ properties; ("additionalProperties", Bool false) ] in
      is "no others" true no_others whole;
      is "but one" false no_others (whole @ [ ("_id", i 1) ]);
      let depends = [ ("dependencies", d (numbers n (fun k -> l [ Bson.str (name ((k + 1) mod n)) ]))) ] in
      is "each needs the next" true depends whole;
      is "and the last the first" (n = 1) depends short;
      let one_of = [ ("properties", d [ ("a", d [ ("enum", l (List.init n (fun k -> d [ ("x", i k); ("y", i 0) ]))) ]) ]) ] in
      is "one of these" true one_of [ ("a", d [ ("y", i 0); ("x", i (n - 1)) ]) ];
      is "none of these" false one_of [ ("a", d [ ("y", i 0); ("x", i n) ]) ])

let%test_unit "the outputs of a window" =
  let refused paths =
    let output = d (List.map (fun path -> (path, d [ ("$sum", i 1) ])) paths) in
    match Aggregate.compile [ d [ ("$setWindowFields", d [ ("output", output) ]) ] ] with _ -> false | exception Refused.Refused (6307900, _) -> true
  in
  each (fun n what ->
      let paths = List.init n (fun k -> name k ^ ".a") in
      check ("beside each other" ^ what) (not (refused (paths @ [ "f0.b"; "f0.ab"; "f" ])));
      List.iter (fun one -> check (one ^ what) (refused (paths @ [ one ]) && refused (one :: paths))) [ "f0"; "f0.a.b"; "f0.a" ])

let%test_unit "variables, of which the last one of a name counts" =
  each (fun n what ->
      let vars = Vars.make (List.init (2 * n) (fun k -> (name (k mod n), ref (i k)))) in
      check ("each" ^ what) (List.for_all (fun k -> Option.map ( ! ) (Vars.find vars (name k)) = Some (i (n + k))) (List.init n Fun.id));
      check ("one more" ^ what) (Vars.find vars (name n) = None))

(* what is looked for in "aaaaaaaa" can agree nearly to its end wherever it is tried *)
let%test_unit "one text in another" =
  Random.init 3;
  let text n = String.init (Random.int n) (fun _ -> if Random.int 8 = 0 then 'b' else 'a') in
  let find op s sub = run_on [] (d [ (op, l [ Bson.str s; Bson.str sub ]) ]) in
  let naive s sub =
    let rec go i = if i + String.length sub > String.length s then -1 else if String.sub s i (String.length sub) = sub then i else go (i + 1) in
    i (go 0)
  in
  let same s sub =
    let expected = naive s sub in
    check_doc "$indexOfBytes" expected (find "$indexOfBytes" s sub);
    check_doc "$indexOfCP" expected (find "$indexOfCP" s sub);
    check "a pattern" (Pattern.matches (Pattern.compile sub) s = (expected <> i (-1)))
  in
  for _ = 1 to 2000 do same (text 40) (text 6) done;
  for _ = 1 to 200 do same (text 3000) (text 50) done;
  let long = String.make 1_000_000 'a' and half = String.make 30_000 'a' in
  List.iter (fun op -> check_doc (op ^ " in a long one") (i (-1)) (find op long (half ^ "b"))) [ "$indexOfBytes"; "$indexOfCP" ];
  check_doc "that is there" (i 970_000) (find "$indexOfBytes" (long ^ "b") (half ^ "b"));
  check "a pattern in a long one" (not (Pattern.matches (Pattern.compile (half ^ "b")) long));
  check_eq "what stands instead of it" ~show:string_of_int ~expected:1_000_000
    ~got:(match run_on [] (d [ ("$replaceAll", d [ ("input", Bson.str long); ("find", Bson.str (half ^ "b")); ("replacement", Bson.str "") ]) ]) with String s -> String.length s | _ -> 0)

let () = exit (run ())
