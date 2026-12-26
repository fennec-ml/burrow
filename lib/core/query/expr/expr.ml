open Refused
open Term

(* ---- variables and paths ------------------------------------------------------------ *)

let root = Computed { form = Root; run = (fun env -> env.root) }

(* The clock is asked once, when the time is first wanted. *)
let at_one_time (vars : Vars.t) = if Option.is_some (Vars.find vars "NOW") then vars else Vars.and_ ~fixed:vars.fixed [ ("NOW", ref missing) ] vars

let now scope =
  let time = Option.get (Vars.find scope.vars "NOW") in
  match !time with
  | Date ms -> ms
  | _ -> let ms = !Calendar.now () in time := Date ms; ms

let variable scope name =
  match List.assoc_opt name scope.locals with
  | Some t ->
    scope.frame.used <- t :: scope.frame.used;
    t
  | None -> (
    match (name, Vars.find scope.vars name) with
    | "NOW", _ -> Constant (Date (now scope))
    | _, Some cell -> if scope.vars.fixed then Constant !cell else Computed { form = Cell cell; run = (fun _ -> !cell) }
    | ("ROOT" | "CURRENT"), None -> if scope.vars.meta <> [] then Computed { form = Root; run = (fun env -> Scored.bare env.root) } else root
    | "REMOVE", None -> Constant missing
    | "CLUSTER_TIME", None -> Constant (Timestamp { t = Int64.to_int (Int64.div (now scope) 1000L); i = 1 })
    | "USER_ROLES", None -> Constant (Array [])
    | _ -> refuse 17276 "Use of undefined variable: %s" name)

let path scope s =
  if String.starts_with ~prefix:"$$" s then begin
    let path = String.sub s 2 (String.length s - 2) in
    let name = Path.top path in
    check_name ~own:true name;
    let start = variable scope name in
    along (List.tl (Path.names path)) start
  end
  else if s = "$" then refuse 16872 "'$' is no path"
  else
    (* CURRENT is one of its names *)
    let is_another = List.mem_assoc "CURRENT" scope.locals || Option.is_some (Vars.find scope.vars "CURRENT") in
    match (Path.names ~most:(Path.most - 1) (String.sub s 1 (String.length s - 1)), is_another) with
    | [ name ], false -> Computed { form = Along ([ name ], root); run = (fun env -> match env.root with Document d -> field name d | _ -> missing) }
    | names, _ -> along names (variable scope "CURRENT")

(* ---- objects and arrays --------------------------------------------------------------- *)

let[@tail_mod_cons] rec present env = function
  | [] -> []
  | (name, t) :: rest -> (
    turn env;
    match value env t with v when v == missing -> present env rest | v -> (name, v) :: present env rest)

let document fields =
  if List.for_all (fun (_, t) -> is_constant t) fields then Constant (Document (present (nowhere ()) fields))
  else Computed { form = Object fields; run = (fun env -> Document (present env fields)) }

let array terms =
  let all = many terms in
  let values env = Bson.Array (List.map (fun t -> or_null (value env t)) all) in
  if List.for_all is_constant terms then Constant (values (nowhere ())) else Computed { form = Elements terms; run = values }

(* ---- operators -------------------------------------------------------------------------- *)

let operator op =
  let rec first = function [] -> None | find :: rest -> ( match find op with None -> first rest | found -> found) in
  first
    [ Arithmetic.find; Logic.find; Strings.find; Regexes.find; Types.find; Convert.find; Extended.find; Objects.find; Arrays.find; Loops.find;
      Sets.find; Gather.find; Dates.find; Hashes.find; Vectors.find; Fresh.find ]

let rec build scope e =
  Pace.step ();
  match term scope e with Constant v when scope.late -> Computed { form = Always v; run = (fun _ -> v) } | t -> t

and term scope (e : Bson.t) =
  match e with
  | String s when Bson.is_operator_key s -> path scope s
  | Document [ (op, arg) ] when Bson.is_operator_key op -> (
    match operator op with Some f -> f { op; arg; scope } | None -> refuse 168 "Unrecognized expression '%s'" op)
  | Document ((op, _) :: _) when Bson.is_operator_key op -> refuse 15983 "An object representing an expression must have exactly one field: %s" (Bson.to_string e)
  | Document fields ->
    let seen = Hashtbl.create 8 in
    let add read (name, e) =
      Path.check_name ~alone:true name;
      if Hashtbl.mem seen name then refuse 16406 "there are two fields '%s'" name;
      Hashtbl.add seen name ();
      (name, build scope e) :: read
    in
    document (List.rev (List.fold_left add [] fields))
  | Array l -> array (List.map (build scope) l)
  | v -> Constant v

type t = { term : Term.t; size : int; spec : Bson.t }

let compile ?(vars = Vars.none) ?(late = false) e =
  let frame = { size = 0; failed = None; used = [] } in
  let term = build { vars = at_one_time vars; locals = []; depth = 0; late; frame; build } e in
  Option.iter raise frame.failed;
  { term; size = frame.size; spec = e }

(* a few without a call of C *)
let slots = function 0 -> [||] | 1 -> [| missing |] | 2 -> [| missing; missing |] | 3 -> [| missing; missing; missing |] | n -> Array.make n missing
let run { term; size; _ } root = value { root; slots = slots size; turns = 0 } term

let%fixture refused what code f = Hunt_unit.check_raises what (function Refused.Refused (c, _) -> c = code | _ -> false) f

(* what takes so many of something, and what it says to one more *)
let%fixture up_to most code what f =
  ignore (f most);
  refused (Printf.sprintf "%s: %d" what (most + 1)) code (fun () -> f (most + 1))

let%test_unit "the characters to trim" =
  let trim n = run (compile (Bson.doc [ ("$trim", Bson.doc [ ("input", Bson.str "x"); ("chars", Bson.str (String.make n 'a')) ]) ])) Null in
  up_to 4096 12066800 "$trim" trim

let%fixture hash () =
  run (compile (Bson.doc [ ("$hexHash", Bson.doc [ ("input", Bson.str "$a"); ("algorithm", Bson.str "sha256") ]) ])) (Bson.doc [ ("a", Bson.str "abc") ])

let%test "the first hashes of all can be made by several" =
  let all = List.map Domain.join (List.init 4 (fun _ -> Domain.spawn hash)) in
  List.for_all (fun v -> v = Bson.str "BA7816BF8F01CFEA414140DE5DAE2223B00361A396177A9CB410FF61F20015AD") all

(* ends after so many questions, for none of these would ever end *)
let%fixture asked_within most f =
  let n = ref 0 in
  Pace.make_room := (fun () -> incr n; if !n > most then raise Exit);
  Fun.protect f ~finally:(fun () -> Pace.make_room := ignore)

let%fixture ends what f = Hunt_unit.check_raises what (fun e -> e = Exit) (fun () -> asked_within 100 f)

(* a value that has another one in it twice, which has another one in it twice ... *)
let%fixture rec doubled n inside = if n = 0 then inside else let v = doubled (n - 1) inside in Bson.array [ v; v ]

let%test_unit "a value whose parts are in it twice [budget 1500ms: the beginning of what has no end, seven times]" =
  let one () = doubled 60 (Bson.int 1) in
  ends "comparing" (fun () -> Bson.compare (one ()) (one ()));
  ends "hashing" (fun () -> Bson.hash (one ()));
  Hunt_unit.check "but not with itself" (let v = one () in asked_within 1 (fun () -> Bson.compare v v) = 0);
  Hunt_unit.check "its beginning is shown" (String.length (Bson.brief (one ())) < 11_000);
  let long = Bson.brief (Bson.str (String.concat "" ("-" :: List.init 100_000 (Fun.const "ü")))) in
  Hunt_unit.check "and that of a long text, up to a whole letter" (String.length long < 11_000 && String.is_valid_utf_8 long);
  Hunt_unit.check "what is short is shown whole" (Bson.brief (doubled 3 (Bson.int 1)) = Bson.to_string (doubled 3 (Bson.int 1)));
  let run e = run (compile e) (Bson.doc [ ("a", one ()); ("b", one ()) ]) in
  ends "in a set" (fun () -> run (Bson.doc [ ("$setUnion", Bson.array [ Bson.array [ Bson.str "$a" ]; Bson.array [ Bson.str "$b" ] ]) ]));
  ends "as a hashed key" (fun () -> run (Bson.doc [ ("$toHashedIndexKey", Bson.str "$a") ]));
  ends "as the key of an index" (fun () -> Key_codec.encode (one ()));
  ends "with sort keys for its texts" (fun () -> Collation.value (Some { document = Null; key = Fun.id; letters = [||] }) (one ()));
  Hunt_unit.check_raises "as BSON" (function Refused.Refused (10334, _) -> true | _ -> false) (fun () -> Codec.encode (Bson.doc [ ("a", doubled 23 (Bson.int 1)) ]));
  Hunt_unit.check_raises "its size" (function Refused.Refused (10334, _) -> true | _ -> false) (fun () -> Codec.length (Bson.doc [ ("a", doubled 23 (Bson.int 1)) ]));
  Hunt_unit.check_raises "as a text" (function Refused.Refused (10334, _) -> true | _ -> false) (fun () -> run (Bson.doc [ ("$toString", Bson.str "$a") ]))

let%test_unit "long lists, texts and patterns" =
  let run e = run (compile e) (Bson.doc [ ("a", Bson.str (String.make 60 'a')) ]) in
  let range n = Bson.doc [ ("$range", Bson.array [ Bson.int 0; Bson.int n ]) ] in
  let map input inside = Bson.doc [ ("$size", Bson.doc [ ("$map", Bson.doc [ ("input", input); ("in", inside) ]) ]) ] in
  ends "a map in a map" (fun () -> run (map (range 10_000) (map (range 10_000) (Bson.str "$$this"))));
  ends "a pattern" (fun () -> run (Bson.doc [ ("$regexMatch", Bson.doc [ ("input", Bson.str "$a"); ("regex", Bson.str "(a*)*(a*)*(a*)*b\\1") ]) ]));
  ends "a sort" (fun () -> run (Bson.doc [ ("$sortArray", Bson.doc [ ("input", range 1_000_000); ("sortBy", Bson.int (-1)) ]) ]))

let%fixture name k = Printf.sprintf "f%d" k
let%fixture numbers n f = List.init n (fun k -> (name k, f k))
let%fixture check_doc what expected got = Hunt_unit.check_eq what ~show:Bson.to_string ~equal:Bson.same ~expected ~got

(* a few and many, on both sides of where a table is made *)
let%fixture sizes = [ 1; 15; 16; 17; 40; 600 ]

let%fixture each f = List.iter (fun n -> f n (Printf.sprintf " (%d)" n)) sizes

let%test_unit "objects that are put together" =
  each (fun n what ->
      let merged l = run (compile (Bson.doc [ ("$mergeObjects", Bson.array (List.map (fun o -> Bson.doc [ ("$literal", o) ]) l)) ])) Null in
      let first = Bson.doc (numbers n Bson.int) in
      check_doc ("in its place" ^ what) (Bson.doc (("f0", Bson.int 9) :: List.tl (numbers n Bson.int) @ [ ("z", Bson.int 1) ])) (merged [ first; Bson.doc [ ("z", Bson.int 0); ("f0", Bson.int 9); ("z", Bson.int 1) ] ]);
      check_doc ("many into one" ^ what) (Bson.doc (("z", Bson.int 0) :: numbers n Bson.int)) (merged [ Bson.doc [ ("z", Bson.int 0) ]; first ]);
      check_doc ("three" ^ what) (Bson.doc (numbers n Bson.int @ [ ("y", Bson.int 1); ("x", Bson.int 2) ])) (merged [ first; Null; Bson.doc [ ("y", Bson.int 1) ]; Bson.doc [ ("x", Bson.int 2) ]; first ]))

let%fixture run_on doc e = run (compile e) (Bson.doc doc)

let%test_unit "a value in a list, that is written down or read from a field [budget 300ms: lists of every kind]" =
  let of_every_kind k : Bson.t =
    match k mod 7 with
    | 0 -> Bson.int k
    | 1 -> Float (float_of_int k)
    | 2 -> Bson.str (name k)
    | 3 -> Bson.array [ Bson.int k ]
    | 4 -> Bson.doc [ ("a", Bson.int k) ]
    | 5 -> Decimal128 (string_of_int k)
    | _ -> Date (Int64.of_int k)
  in
  each (fun n what ->
      let some = Bson.array (List.init n of_every_kind) in
      let ask list v = run_on [ ("l", some); ("v", v) ] (Bson.doc [ ("$in", Bson.array [ Bson.str "$v"; list ]) ]) in
      let same v = let written = ask (Bson.doc [ ("$literal", some) ]) v in check_doc ("$in " ^ Bson.to_string v ^ what) (ask (Bson.str "$l") v) written; written = Bool true in
      Hunt_unit.check "each of them is" (List.for_all same (List.init n of_every_kind));
      Hunt_unit.check "whatever kind of number it is" (List.for_all same [ Float 0.; Int64 0L; Decimal128 "0" ]);
      Hunt_unit.check "nothing else" (not (List.exists same [ Null; Bson.int (-1); Bson.int 2; Bson.array [ Bson.int 2 ]; Bson.doc [ ("b", Bson.int 4) ]; Bson.str "" ]));
      check_doc "nor what is not there" (Bool false) (run_on [] (Bson.doc [ ("$in", Bson.array [ Bson.str "$v"; some ]) ])))

(* what is looked for in "aaaaaaaa" can agree nearly to its end wherever it is tried *)
let%test_unit "one text in another [budget 300ms: texts by chance]" =
  Random.init 3;
  let text n = String.init (Random.int n) (fun _ -> if Random.int 8 = 0 then 'b' else 'a') in
  let find op s sub = run_on [] (Bson.doc [ (op, Bson.array [ Bson.str s; Bson.str sub ]) ]) in
  let naive s sub =
    let rec go i = if i + String.length sub > String.length s then -1 else if String.sub s i (String.length sub) = sub then i else go (i + 1) in
    Bson.int (go 0)
  in
  let same s sub =
    let expected = naive s sub in
    check_doc "$indexOfBytes" expected (find "$indexOfBytes" s sub);
    check_doc "$indexOfCP" expected (find "$indexOfCP" s sub);
    Hunt_unit.check "a pattern" (Pattern.matches (Pattern.compile sub) s = (expected <> Bson.int (-1)))
  in
  for _ = 1 to 2000 do same (text 40) (text 6) done;
  for _ = 1 to 200 do same (text 3000) (text 50) done;
  let long = String.make 1_000_000 'a' and half = String.make 30_000 'a' in
  List.iter (fun op -> check_doc (op ^ " in a long one") (Bson.int (-1)) (find op long (half ^ "b"))) [ "$indexOfBytes"; "$indexOfCP" ];
  check_doc "that is there" (Bson.int 970_000) (find "$indexOfBytes" (long ^ "b") (half ^ "b"));
  Hunt_unit.check "a pattern in a long one" (not (Pattern.matches (Pattern.compile (half ^ "b")) long));
  Hunt_unit.check_eq "what stands instead of it" ~show:string_of_int ~expected:1_000_000
    ~got:(match run_on [] (Bson.doc [ ("$replaceAll", Bson.doc [ ("input", Bson.str long); ("find", Bson.str (half ^ "b")); ("replacement", Bson.str "") ]) ]) with String s -> String.length s | _ -> 0)

let term t = t.term

let map form f t =
  let of_term = function Constant v -> Constant (f v) | Computed _ as term -> Computed { form = form term; run = (fun env -> f (value env term)) } in
  { t with term = of_term t.term }

let unless_array t other =
  match t.term with
  | Constant _ -> t
  | Computed _ as term ->
    let is_array = Computed { form = Operator ("$isArray", [ term ]); run = (fun env -> Bool (match value env term with Array _ -> true | _ -> false)) } in
    let run env = match value env term with Array _ -> other env.root | v -> v in
    { t with term = Computed { form = Operator ("$cond", [ is_array; opaque (fun env -> other env.root); term ]); run } }

let constant { term; _ } = match term with Constant v -> Some v | Computed _ -> None
let missing = missing
let truthy = truthy

let names t =
  match t.term with
  | Computed { form = Root; _ } -> Some []
  | Computed { form = Along (names, Computed { form = Root; _ }); _ } -> Some names
  | _ -> None

let%fixture expression json = compile (Option.get (Bson.get (Ejson.of_string ("{\"e\":" ^ json ^ "}")) "e"))

let%test_unit "what only lies in the document is no work" =
  let is json expected =
    Hunt_unit.check_eq json ~show:(Option.fold ~none:"none" ~some:(fun names -> "$" ^ String.concat "." names)) ~expected ~got:(names (expression json))
  in
  is {|"$a.b"|} (Some [ "a"; "b" ]);
  is {|"$$ROOT.a"|} (Some [ "a" ]);
  is {|"$$CURRENT.a.b"|} (Some [ "a"; "b" ]);
  is {|"$$ROOT"|} (Some []);
  is {|"a"|} None;
  is {|{"$abs": "$a"}|} None;
  is {|{"$let": {"vars": {"CURRENT": "$b"}, "in": "$a"}}|} None;
  let vars = Vars.make [ ("CURRENT", ref (Bson.doc [ ("a", Int 5) ])) ] in
  Hunt_unit.check "of another document" (names (compile ~vars (Bson.str "$a")) = None)

(* what comes to an object is not always written as one: a [$let] can *)
let parts t =
  match (t.term, t.spec) with
  | Computed { form = Object parts; _ }, Document ((name, _) :: _ as specs) when not (Bson.is_operator_key name) ->
    Some (List.map2 (fun (name, term) (_, spec) -> (name, { t with term; spec })) parts specs)
  | _ -> None

let paths = Reads.paths

(* a path with .? behind it asks only what is there *)
let%fixture said () =
  let one path = if String.ends_with ~suffix:Path.kind path then String.sub path 0 (String.length path - 1) ^ "?" else path in
  function None -> "all" | Some paths -> String.concat " " (List.map one paths)

let%fixture reads_of_reads expected e = Hunt_unit.check_eq e ~show:Fun.id ~expected ~got:((said ()) (paths (Ejson.of_string e)))

let%test_unit "paths" =
  reads_of_reads "a.b" {|"$a.b"|};
  reads_of_reads "a c.d" {|{"$add": ["$c.d", 1, "$a"]}|};
  reads_of_reads "a.b" {|"$$ROOT.a.b"|};
  reads_of_reads "a" {|"$$CURRENT.a"|};
  reads_of_reads "all" {|{"$bsonSize": "$$ROOT"}|};
  reads_of_reads "all" {|{"$cond": ["$a", "$$DESCEND", "$$PRUNE"]}|};
  reads_of_reads "" {|["a", {"$literal": "$a"}, "$$NOW", {"$const": {"$add": ["$a"]}}]|};
  reads_of_reads "a b" {|{"$dateDiff": {"startDate": "$a", "endDate": "$b", "unit": "day"}}|};
  reads_of_reads "a b.c" {|{"_id": {"k": "$a"}, "n": {"$sum": "$b.c"}}|};
  reads_of_reads "a b" {|{"best": {"$topN": {"n": 2, "sortBy": {"a": -1}, "output": "$b"}}}|};
  (* what it is only there: elsewhere it is a name as any other *)
  reads_of_reads "a b" {|{"sortBy": {"field": "$a", "direction": "$b"}}|};
  reads_of_reads "a b" {|{"_id": {"sortBy": {"k": "$a"}}, "sortBy": {"$sum": "$b"}}|};
  reads_of_reads "a b" {|{"$mergeObjects": [{"sortBy": {"x": "$a"}}, {"output": {"sortBy": {"y": "$b"}}}]}|}

let%test_unit "what is there, and nothing that is in it" =
  reads_of_reads "a.?" {|{"$size": "$a"}|};
  reads_of_reads "a.?" {|{"$type": ["$a"]}|};
  reads_of_reads "a.? b.c.?" {|{"$and": ["$a", {"$not": ["$b.c"]}]}|};
  reads_of_reads "a.?" {|{"$ne": ["$a", null]}|};
  reads_of_reads "a.?" {|{"$gt": [[], "$a"]}|};
  reads_of_reads "a" {|{"$eq": ["$a", 5]}|};
  reads_of_reads "a" {|{"$eq": ["$a", {}]}|};
  reads_of_reads "?" {|{"$type": "$$ROOT"}|}

let%test_unit "one of several" =
  reads_of_reads "a.? b c" {|{"$cond": ["$a", "$b", "$c"]}|};
  reads_of_reads "a.? b.? c.?" {|{"$size": {"$cond": {"if": "$a", "then": "$b", "else": "$c"}}}|};
  reads_of_reads "a a.? b b.?" {|{"$ifNull": ["$a", "$b"]}|};
  reads_of_reads "a.? a.x b.? b.x" {|{"$let": {"vars": {"v": {"$ifNull": ["$a", "$b"]}}, "in": "$$v.x"}}|};
  reads_of_reads "a.? b.? c.?" {|{"$size": {"$switch": {"branches": [{"case": "$a", "then": "$b"}], "default": "$c"}}}|}

let%test_unit "variables" =
  reads_of_reads "a.x b.?" {|{"$let": {"vars": {"v": "$a", "w": "$b"}, "in": [{"$type": "$$w"}, "$$v.x"]}}|};
  reads_of_reads "" {|{"$let": {"vars": {"v": "$a"}, "in": 1}}|};
  reads_of_reads "a.x" {|{"$let": {"vars": {"CURRENT": "$a"}, "in": "$x"}}|};
  reads_of_reads "b.x" {|{"$let": {"vars": {"v": "$a"}, "in": {"$let": {"vars": {"v": "$b"}, "in": "$$v.x"}}}}|};
  reads_of_reads "a.x.y" {|{"$let": {"vars": {"v": "$a"}, "in": {"$let": {"vars": {"w": "$$v.x"}, "in": "$$w.y"}}}}|};
  (* a variable of somebody else, as those of a $lookup *)
  reads_of_reads "a" {|{"$add": ["$$theirs.x", "$a"]}|}

let%test_unit "what is asked of the elements" =
  reads_of_reads "b l.? l.x l.y.z" {|{"$map": {"input": "$l", "as": "e", "in": {"$add": ["$$e.x", "$$e.y.z", "$b"]}}}|};
  reads_of_reads "l.?" {|{"$map": {"input": "$l", "in": 1}}|};
  reads_of_reads "l" {|{"$map": {"input": "$l", "in": "$$this"}}|};
  (* one that is no document is only counted if fields are asked for, so what it is takes all *)
  reads_of_reads "l" {|{"$map": {"input": "$l", "in": {"$type": "$$this"}}}|};
  reads_of_reads "l" {|{"$map": {"input": "$l", "in": {"$size": "$$this"}}}|};
  reads_of_reads "l.? l.x.?" {|{"$map": {"input": "$l", "in": {"$size": "$$this.x"}}}|};
  reads_of_reads "l.? l.x" {|{"$map": {"input": "$l", "as": "CURRENT", "in": "$x"}}|};
  reads_of_reads "o.? o.l.? o.l.price o.l.qty"
    {|{"$sum": {"$map": {"input": "$o", "as": "o", "in": {"$sum": {"$map": {"input": "$$o.l", "in": {"$multiply": ["$$this.qty", "$$this.price"]}}}}}}}|};
  reads_of_reads "l.? l.x l.y" {|{"$reduce": {"input": "$l", "initialValue": {"$max": "$l.y"}, "in": {"$add": ["$$value.z", "$$this.x"]}}}|};
  reads_of_reads "l.? l.x" {|{"$reduce": {"input": "$l", "as": "e", "valueAs": "this", "initialValue": 0, "in": {"$add": ["$$this", "$$e.x"]}}}|};
  reads_of_reads "l.? m.? m.x" {|{"$map": {"input": "$l", "as": "value", "in": {"$reduce": {"input": "$m", "initialValue": {}, "in": {"$add": ["$$value.y", "$$this.x"]}}}}}|};
  reads_of_reads "l" {|{"$filter": {"input": "$l", "cond": "$$this.x"}}|};
  reads_of_reads "l.? l.x n" {|{"$size": {"$filter": {"input": "$l", "cond": {"$gt": ["$$this.x", 1]}, "limit": "$n"}}}|};
  reads_of_reads "l.? l.x l.y" {|{"$map": {"input": {"$filter": {"input": "$l", "cond": {"$gt": ["$$this.x", 1]}}}, "in": "$$this.y"}}|}

let%test_unit "some of the elements" =
  let x_of e = {|{"$map": {"input": |} ^ e ^ {|, "in": "$$this.x"}}|} and one e = {|{"$let": {"vars": {"one": |} ^ e ^ {|}, "in": "$$one.x"}}|} in
  reads_of_reads "l" {|{"$first": "$l"}|};
  reads_of_reads "l.? l.x" (one {|{"$last": "$l"}|});
  reads_of_reads "l.? l.x n" (one {|{"$arrayElemAt": ["$l", "$n"]}|});
  reads_of_reads "l" {|{"$type": {"$first": "$l"}}|};
  reads_of_reads "l.? l.x n" (x_of {|{"$slice": ["$l", "$n"]}|});
  reads_of_reads "l.?" {|{"$size": {"$slice": ["$l", 3]}}|};
  reads_of_reads "l.? l.x m.? m.x" (x_of {|{"$concatArrays": ["$l", {"$reverseArray": "$m"}]}|});
  reads_of_reads "l.? l.x l.y" (x_of {|{"$sortArray": {"input": "$l", "sortBy": {"y": -1}}}|});
  reads_of_reads "l" (x_of {|{"$sortArray": {"input": "$l", "sortBy": 1}}|});
  reads_of_reads "l.? l.x l.y n" (x_of {|{"$topN": {"input": "$l", "sortBy": {"y": -1}, "n": "$n"}}|});
  reads_of_reads "l.? l.x l.y" (one {|{"$bottom": {"input": "$l", "sortBy": {"y": -1}}}|});
  reads_of_reads "l" {|{"$type": {"$top": {"input": "$l", "sortBy": {"y": -1}}}}|};
  reads_of_reads "l.? l.x n" (x_of {|{"$lastN": {"input": "$l", "n": "$n"}}|})

let%test_unit "a field by its name" =
  reads_of_reads "? a" {|{"$getField": "a"}|};
  reads_of_reads "? $a.x" {|{"$let": {"vars": {"v": {"$getField": {"$literal": "$a"}}}, "in": "$$v.x"}}|};
  reads_of_reads "b.? b.a" {|{"$getField": {"field": "a", "input": "$b"}}|};
  reads_of_reads "l" {|{"$map": {"input": "$l", "in": {"$getField": {"field": "a", "input": "$$this"}}}}|};
  (* no path can say these *)
  reads_of_reads "all" {|{"$getField": "a.b"}|};
  reads_of_reads "b" {|{"$getField": {"field": "a.b", "input": "$b"}}|};
  reads_of_reads "a b" {|{"$getField": {"field": "$a", "input": "$b"}}|}

let%test_unit "of several with one name the last one counts" =
  reads_of_reads "b.?" {|{"$map": {"input": "$a", "input": "$b", "in": 1}}|};
  reads_of_reads "a b" {|{"$let": {"vars": {"v": "$a", "v": "$b"}, "in": "$$v"}}|}

let%test_unit "many fields, and one in the other" =
  let fields n = String.concat ", " (List.init n (fun k -> Printf.sprintf {|"$$this.f%02d"|} k)) in
  let of_all n = Printf.sprintf {|{"$map": {"input": "$l", "in": {"$sum": [%s]}}}|} (fields n) in
  Hunt_unit.check "up to 64 each by itself" (List.length (Option.get (paths (Ejson.of_string (of_all 64)))) = 65);
  reads_of_reads "l" (of_all 65);
  (* here twice as many paths are asked for on each level *)
  let rec deep n = if n = 0 then {|"$$v"|} else Printf.sprintf {|{"$let": {"vars": {"v": {"$ifNull": ["$$v.a", "$$v.b"]}}, "in": %s}}|} (deep (n - 1)) in
  reads_of_reads "a" (Printf.sprintf {|{"$let": {"vars": {"v": "$a"}, "in": %s}}|} (deep 60))

let reads t = paths t.spec
let fields e = Option.map Path.tops (paths e)
