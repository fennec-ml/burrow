(* Functions in JavaScript, see lib/javascript. What they give is in conformance/javascript.txt, and here is what they must not do. *)
open Support

let with_functions f =
  let before = !Query.Script.library in
  Burrow_javascript.install ();
  Fun.protect ~finally:(fun () -> Query.Script.library := before) f

(* without what an engine says of a text that is no JavaScript *)
let without_reason answer =
  let part = "SyntaxError: " in
  let n = String.length part in
  let rec go at = if at + n > String.length answer then answer else if String.sub answer at n = part then String.sub answer 0 at else go (at + 1) in
  go 0

(* and without the lines that name places in a mongod's own scripts: in JSON the end of a line is a backslash and an n *)
let alike answer = String.split_on_char '\\' (without_reason answer) |> List.filter (fun line -> not (contains line "@src/mongo/")) |> String.concat "\\"

let%test_unit "as a real mongod answers" = with_functions (fun () -> as_recorded ~alike "javascript")

let func body args = d [ ("$function", d [ ("body", s body); ("args", l args); ("lang", s "js") ]) ]
let project e = d [ ("$project", d [ ("r", e) ]) ]
let group id e = d [ ("$group", d [ ("_id", id); ("r", e) ]) ]

let accumulator init accumulate args more =
  let parts = [ ("init", s init); ("accumulate", s accumulate); ("accumulateArgs", l args); ("merge", s "function(a, b) { throw 5 }"); ("lang", s "js") ] in
  d [ ("$accumulator", d (parts @ more)) ]

let sum = accumulator "function() { return {n: 0, sum: 0} }" "function(state, v) { state.n++; state.sum += v; return state }" [ s "$n" ] []
let pipeline ?(more = []) stages = [ ("aggregate", s "c"); ("pipeline", l stages); ("cursor", d []) ] @ more

let%test_unit "without the library there are none" =
  with_client (fun _ run ->
      let where v = [ ("find", s "c"); ("filter", d [ ("$where", v) ]) ] in
      refused 6108304 (fun () -> run (where (s "true")));
      refused 2 (fun () -> run (where (s "")));
      let square = project (func "function(n) { return n * n }" [ s "$n" ]) and all = group Null sum in
      check "nobody has called one yet" (batch (run (pipeline [ square ])) = [] && batch (run (pipeline [ all ])) = []);
      ignore (run [ ("insert", s "c"); ("documents", l [ d [ ("n", i 5) ] ]) ]);
      List.iter (fun stage -> refused 31264 (fun () -> run (pipeline [ stage ]))) [ square; all ];
      let sum = [ ("map", s "function() { emit(1, 1) }"); ("reduce", s "function() { return 1 }"); ("out", d [ ("inline", i 1) ]) ] in
      refused 31264 (fun () -> run (("mapReduce", s "c") :: sum));
      is "of one that is not there" "results" (l []) (run (("mapReduce", s "none") :: sum)))

(* what a function says of ten documents, whose _id are the first numbers *)
let with_ten f =
  with_functions @@ fun () ->
  with_client (fun server run ->
      ignore (run [ ("insert", s "c"); ("documents", l (List.init 10 (fun n -> d [ ("_id", i n); ("n", i (n * n)); ("l", l [ i n ]) ]))) ]);
      f server run (fun ?(more = []) text -> ids (run ([ ("find", s "c"); ("filter", d [ ("$where", s text) ]) ] @ more))))

let some = l [ i 3; i 4; i 5; i 6; i 7; i 8; i 9 ]
let is_right where = check_eq "one that is as it should be" ~show:Bson.to_string ~equal:Bson.equal ~expected:some ~got:(where "this.n > 5")

let%test_unit "one that goes on for ever lets others work, and ends when its command does" =
  with_ten (fun server run where ->
      let endless = "while (true) {}" and other = server.connect () in
      let ended = ref false and answers = ref 0 in
      let count () =
        while not !ended do
          is "another one" "n" (i 10) (Client.run other ~db:"t" [ ("count", s "c") ]);
          incr answers
        done
      in
      let limited () =
        refused 50 (fun () -> where ~more:[ ("maxTimeMS", i 200) ] endless);
        ended := true
      in
      Eio.Fiber.both limited count;
      check (Printf.sprintf "%d answers meanwhile" !answers) (!answers > 2);
      let rec kill () =
        match get "inprog.0.opid" (Client.run other ~db:"admin" [ ("currentOp", i 1); ("command.find", s "c") ]) with
        | Null -> Eio.Fiber.yield (); kill ()
        | id -> ignore (Client.run other ~db:"admin" [ ("killOp", i 1); ("op", id) ])
      in
      Eio.Fiber.both (fun () -> refused 11601 (fun () -> where endless)) kill;
      let update = d [ ("q", d [ ("$where", s endless) ]); ("u", d [ ("$set", d [ ("x", i 1) ]) ]) ] in
      refused 50 (fun () -> run [ ("update", s "c"); ("updates", l [ update ]); ("maxTimeMS", i 50) ]);
      is_right where)

let%test_unit "one that wants all memory, or the whole stack, is refused" =
  with_ten (fun _ _ where ->
      refused 139 (fun () -> where "var l = []; while (true) l.push('x' + l.length)");
      refused 139 (fun () -> where "var s = 'x'; while (true) s += s");
      refused 139 (fun () -> where "(function f() { return f() + 1 })()");
      is_right where)

let%test_unit "what one query does to JavaScript itself, another does not see" =
  with_ten (fun _ _ where ->
      let changes =
        "if (this._id > 0) return true; x = 5; tojson = ObjectId = null; Object.prototype.n = 9; Array.prototype.push = Object.keys = JSON.stringify = null; \
         Object.defineProperty(Object.prototype, 'l', {get() { throw 5 }}); delete globalThis.Math; true"
      in
      check_eq "all of them" ~expected:10 ~got:(match where changes with Array all -> List.length all | _ -> 0);
      let is_new =
        "typeof x + typeof tojson + typeof ObjectId + typeof ({}).n + typeof [].push + typeof Object.keys + typeof JSON.stringify + typeof ({}).l + \
         typeof Math === 'undefinedfunctionfunctionundefinedfunctionfunctionfunctionundefinedobject'"
      in
      check_eq "nothing of it" ~expected:10 ~got:(match where is_new with Array all -> List.length all | _ -> 0))

let%test_unit "there is no way out" =
  with_ten (fun _ _ where ->
      let none = "require process module std os bjson db load fetch Worker WebAssembly Atomics SharedArrayBuffer setTimeout native \
                  WeakRef FinalizationRegistry" in
      let is_none = "name => typeof globalThis[name] === 'undefined' && new Function('return typeof ' + name)() === 'undefined'" in
      let found = where (Printf.sprintf "'%s'.split(' ').every(%s)" none is_none) in
      check_eq "none of these is there" ~expected:10 ~got:(match found with Array found -> List.length found | _ -> 0);
      refused 139 (fun () -> where "import 'std'");
      check "nor behind a promise" (where "globalThis.got = 0; import('std').then(() => { got = 1 }, () => { got = 2 }); this._id === 0 || got === 2" <> l []);
      refused 2 (fun () -> where "if (!globalThis.kept) kept = this; kept.n >= 0"))

let living = Burrow_javascript.living
let as_many what n = check_eq what ~show:string_of_int ~equal:Int.equal ~expected:n ~got:(living ())
let has_ended what f = let before = living () in f (); as_many what before

let%test_unit "what they have is given back when the command is over" =
  with_ten (fun _ run where ->
      Gc.full_major ();
      let count = func "function() { return count = typeof count == 'undefined' ? 0 : count + 1 }" [] in
      let heavy = "var l = []; while (l.length < 4e5) l.push([l.length])" in
      let until_the_end = heavy ^ "; while (true) {}" and short = [ ("maxTimeMS", i 400) ] in
      has_ended "a find" (fun () -> is_right where);
      has_ended "a stage" (fun () -> ignore (run (pipeline [ project count ])));
      has_ended "one that throws" (fun () -> refused 8 (fun () -> where "throw 5"));
      has_ended "one that cannot be read" (fun () -> refused 139 (fun () -> where "}"));
      has_ended "one that is ended with much memory" (fun () -> refused 50 (fun () -> where ~more:short until_the_end));
      has_ended "one that wants too much" (fun () -> refused 139 (fun () -> where "var l = []; while (true) l.push([1])"));
      let by text more = d ([ ("q", d [ ("$where", s text) ]); ("u", d [ ("$set", d [ ("x", i 1) ]) ]) ] @ more) in
      let update updates = run [ ("update", s "c"); ("updates", l updates); ("ordered", no) ] in
      has_ended "an update" (fun () -> is "of two" "n" (i 2) (update [ by "this.n == 4" []; by "}" []; by "this.n == 9" [] ]));
      (* a cursor holds nothing while it waits, and its functions begin anew with each batch, as those of a mongod do *)
      let batches = ref [] in
      has_ended "a cursor" (fun () ->
          let before = living () in
          let first = run [ ("aggregate", s "c"); ("pipeline", l [ project count ]); ("cursor", d [ ("batchSize", i 4) ]) ] in
          let rec go answer name =
            as_many "while it waits" before;
            batches := l (List.map (get "r") (match get ("cursor." ^ name) answer with Array all -> all | _ -> [])) :: !batches;
            match get "cursor.id" answer with
            | Int64 0L -> ()
            | id -> go (run [ ("getMore", id); ("collection", s "c"); ("batchSize", i 4) ]) "nextBatch"
          in
          go first "firstBatch");
      let turns n = l (List.init n (fun k -> Bson.Float (float k))) in
      check_eq "what they gave" ~show:Bson.to_string ~equal:Bson.equal ~expected:(l [ turns 4; turns 4; turns 2 ]) ~got:(l (List.rev !batches));
      is_right where)

let%test_unit "statements with a function each do not add up" =
  with_ten (fun _ run where ->
      let text k = Printf.sprintf "/* %s */ this.n == 81 && %d >= 0" (String.make 40_000 'x') k in
      let by k = d [ ("q", d [ ("$where", s (text k)) ]); ("u", d [ ("$inc", d [ ("x", i 1) ]) ]) ] in
      let updates = List.init 400 by in
      is "each of them" "n" (i 400) (run [ ("update", s "c"); ("updates", l updates) ]);
      is "and once more" "cursor.firstBatch" (l [ d [ ("x", i 400) ] ])
        (run [ ("find", s "c"); ("filter", d [ ("_id", i 9) ]); ("projection", d [ ("_id", i 0); ("x", i 1) ]) ]);
      is_right where)

let%test_unit "two databases with functions of one name" =
  with_ten (fun server run where ->
      let two = server.connect () in
      let run_two = Client.run two ~db:"two" in
      let stored n = d [ ("_id", s "who"); ("value", Bson.Code (Printf.sprintf "function() { return %d }" n)) ] in
      List.iter
        (fun (run, n) ->
          ignore (run [ ("insert", s "system.js"); ("documents", l [ stored n ]) ]);
          ignore (run [ ("insert", s "d"); ("documents", l [ d [ ("_id", i 1) ]; d [ ("_id", i 2) ] ]) ]))
        [ (run, 1); (run_two, 2) ];
      let who n = d [ ("$where", s (Printf.sprintf "sleep(1); return who() == %d" n)) ] in
      let ask run n = List.length (batch (run [ ("find", s "d"); ("filter", who n) ])) in
      let twenty run n = for _ = 1 to 20 do check "its own" (ask run n = 2 && ask run (3 - n) = 0) done in
      Eio.Fiber.both (fun () -> twenty run 1) (fun () -> twenty run_two 2);
      let op place filter = d [ ("update", i place); ("filter", filter); ("updateMods", d [ ("$inc", d [ ("x", i 1) ]) ]); ("multi", yes) ] in
      let places = l [ d [ ("ns", s "t.d") ]; d [ ("ns", s "two.d") ] ] in
      let bulk ops = Client.run two ~db:"admin" [ ("bulkWrite", i 1); ("ops", l ops); ("nsInfo", places) ] in
      is "each knows its own" "nMatched" (i 8) (bulk [ op 0 (who 1); op 1 (who 2); op 0 (who 1); op 1 (who 2); op 0 (who 2); op 1 (who 1) ]);
      let var text = d [ ("$where", s text) ] in
      let others = [ op 1 (var "typeof all == 'number'"); op 0 (var "all == 5"); op 1 (var "typeof all == 'undefined'") ] in
      is "and what it has set itself" "nMatched" (i 6) (bulk (op 0 (var "(all = 5, true)") :: others));
      is_right where)

let%test_unit "whoever writes in a transaction has the functions of the database, too" =
  with_ten (fun server run where ->
      let client = server.connect () and session = session () in
      ignore (run [ ("insert", s "system.js"); ("documents", l [ d [ ("_id", s "is"); ("value", Bson.Code "function(a, b) { return a == b }") ] ]) ]);
      let by n = d [ ("$where", s (Printf.sprintf "is(this._id, %d)" n)) ] and set = d [ ("$set", d [ ("x", i 1) ]) ] in
      let update n = [ ("update", s "c"); ("updates", l [ d [ ("q", by n); ("u", set) ] ]) ] in
      let delete n = [ ("delete", s "c"); ("deletes", l [ d [ ("q", by n); ("limit", i 1) ] ]) ] in
      List.iteri
        (fun n change ->
          is "outside" "n" (i 1) (run (change (2 * n)));
          is "inside" "n" (i 1) (run (change ((2 * n) + 1) @ first session n));
          ignore (Client.run client ~db:"admin" (commit @ next session n)))
        [ update; delete ];
      check_eq "what they did" ~show:Bson.to_string ~equal:Bson.equal ~expected:(l [ i 0; i 1 ]) ~got:(where "this.x == 1");
      check_eq "and what is gone" ~show:Bson.to_string ~equal:Bson.equal ~expected:(l []) ~got:(where "is(this._id, 2) || is(this._id, 3)"))

let%test_unit "each document is a new one" =
  with_ten (fun _ _ where ->
      let all what text = check_eq what ~expected:10 ~got:(match where text with Array found -> List.length found | _ -> 0) in
      all "it has the prototype that it should have" "var was = Object.getPrototypeOf(this); Object.setPrototypeOf(this, null); return 'hasOwnProperty' in was";
      all "it can be changed" "var could = Object.isExtensible(this); Object.freeze(this); Object.preventExtensions(obj); return could";
      all "nobody has seen it" "if (!globalThis.seen) seen = new WeakSet(); var was = seen.has(this) || seen.has(obj); seen.add(this).add(obj); return !was";
      all "it has no other fields" "var was = 'x' in this; this.x = 1; delete this.n; return !was && 'n' in obj")

(* The time that one takes beyond what it has is for machines that are not the fastest. And that is processor time between two moments in which others can go
   on: for all others the server stands still so long. *)
let%test_unit "whatever it is, there is an answer in time, and the next one is right" =
  with_ten (fun _ run where ->
      let is_question line = line <> "" && line.[0] <> '#' in
      let make_room = !Query.Pace.make_room and last = ref 0. and longest = ref 0. in
      let look () = longest := Float.max !longest (Sys.time () -. !last) in
      Fun.protect ~finally:(fun () -> Query.Pace.make_room := make_room) @@ fun () ->
      (Query.Pace.make_room := fun () -> look (); make_room (); last := Sys.time ());
      let ask ?(ms = 30) text =
        let began = Unix.gettimeofday () in
        last := Sys.time ();
        longest := 0.;
        (match run [ ("find", s "c"); ("filter", d [ ("$where", s text) ]); ("maxTimeMS", i ms); ("limit", i 1) ] with
         | _ -> ()
         | exception Query.Refused.Refused ((50 | 139 | 8 | 2 | 17279), _) -> ());
        let took = Unix.gettimeofday () -. began -. (float ms /. 1000.) in
        look ();
        if took > 2. then fail (Printf.sprintf "%.1f s: %s" took text);
        if !longest > 0.5 then fail (Printf.sprintf "%.1f s in one go: %s" !longest text)
      in
      List.iter ask (List.filter is_question (String.split_on_char '\n' (In_channel.with_open_bin "hostile.txt" In_channel.input_all)));
      (* these are harmless until they are given back, all at once: each looks for itself in the list of the same object, from its end *)
      let weak made = Printf.sprintf "var o = {}, l = []; for (var i = 0; i < 60000; i++) l.push(%s); l.reverse(); l = null; true" made in
      List.iter (fun made -> ask ~ms:700 (weak made)) [ "new WeakMap([[o, 1]])"; "new WeakSet([o])" ];
      is_right where)

let results answer = l (List.map (get "r") (batch answer))

let%test_unit "one that computes ends in time as well, and in every stage" =
  with_ten (fun _ run where ->
      let endless = func "function() { while (true) {} }" [] in
      let forever = accumulator "function() { return 0 }" "function() { while (true) {} }" [] [] in
      let within stages = refused 50 (fun () -> run (pipeline ~more:[ ("maxTimeMS", i 30) ] stages)) in
      List.iter within
        [ [ project endless ]; [ d [ ("$match", d [ ("$expr", endless) ]) ] ]; [ group endless (d [ ("$sum", i 1) ]) ];
          [ group Null (d [ ("$sum", endless) ]) ]; [ group Null forever ]; [ d [ ("$facet", d [ ("a", l [ project endless ]) ]) ] ];
          [ d [ ("$sort", d [ ("n", i 1) ]) ]; d [ ("$addFields", d [ ("x", endless) ]) ] ];
          [ d [ ("$bucketAuto", d [ ("groupBy", endless); ("buckets", i 2) ]) ] ] ];
      let circle = func "function() { const c = Code('x'); c.scope = c; return {c} }" [] in
      refused 17279 (fun () -> run (pipeline [ project circle ]));
      refused 139 (fun () -> run (pipeline [ project (func "function() { let l = []; while (true) l.push([1]) }" []) ]));
      refused 10334 (fun () -> run (pipeline [ project (func "function() { return 'x'.repeat(17 << 20) }" []) ]));
      is_right where)

let%test_unit "a group of any size" =
  with_functions @@ fun () ->
  with_client (fun _ run ->
      let n = 5_003 in
      let doc k = d [ ("_id", i k); ("n", i k); ("g", i (if k < 4_000 then 0 else k mod 7)) ] in
      ignore (run [ ("insert", s "c"); ("documents", l (List.init n doc)) ]);
      let ordered stages = l (batch (run (pipeline (stages @ [ d [ ("$sort", d [ ("_id", i 1) ]) ] ])))) in
      let same what a b = check_eq what ~show:Bson.to_string ~equal:Bson.equal ~expected:(ordered a) ~got:(ordered b) in
      let field name = d [ ("$project", d [ ("r", d [ ("$toInt", s ("$r." ^ name)) ]) ]) ] in
      same "what they add up to" [ group (s "$g") (d [ ("$sum", s "$n") ]) ] [ group (s "$g") sum; field "sum" ];
      same "how many they are" [ group (s "$g") (d [ ("$sum", i 1) ]) ] [ group (s "$g") sum; field "n" ];
      let whole = ("finalize", s "function(all) { return all.map(n => NumberInt(n)) }") in
      let all = accumulator "function() { return [] }" "function(all, n) { all.push(n); return all }" [ s "$n" ] [ whole ] in
      let ints = d [ ("$map", d [ ("input", s "$r"); ("in", d [ ("$toInt", s "$$this") ]) ]) ] in
      same "in their order" [ group (s "$g") (d [ ("$push", s "$n") ]) ] [ group (s "$g") all; project ints ];
      let double = func "function(n) { return n * 2 }" [ s "$n" ] in
      let two = d [ ("$facet", d [ ("a", l [ project double; d [ ("$count", s "n") ] ]); ("b", l [ group Null sum ]) ]) ] in
      let answer = List.hd (batch (run (pipeline [ two ]))) in
      is "one part of a facet" "a.0.n" (i n) answer;
      is "and the other" "b.0.r.n" (Float (float n)) answer)

let%test_unit "one without arguments is called for each document, too" =
  with_ten (fun _ run _ ->
      let turns = func "function() { n = typeof n == 'undefined' ? 0 : n + 1; return n % 2 == 0 }" [] in
      let found stages = l (batch (run (pipeline stages))) in
      let are what expected got = check_eq what ~show:Bson.to_string ~equal:Bson.equal ~expected:(l expected) ~got in
      let group id = d [ ("$group", d [ ("_id", id); ("n", d [ ("$sum", i 1) ]) ]) ] and by_id = d [ ("$sort", d [ ("_id", i 1) ]) ] in
      are "in a condition" [ d [ ("_id", Null); ("n", i 5) ] ] (found [ d [ ("$match", d [ ("$expr", turns) ]) ]; group Null ]);
      are "as the key of a group" [ d [ ("_id", no); ("n", i 5) ]; d [ ("_id", yes); ("n", i 5) ] ] (found [ group turns; by_id ]);
      let within = d [ ("$cond", l [ turns; s "even"; s "odd" ]) ] in
      are "within another expression" [ d [ ("_id", s "even"); ("n", i 5) ]; d [ ("_id", s "odd"); ("n", i 5) ] ] (found [ group within; by_id ]))

let%test_unit "whatever it says, all parts of a facet see the same documents" =
  with_functions @@ fun () ->
  with_client (fun _ run ->
      let up names = d (List.map (fun name -> (name, i 1)) names) in
      ignore (run [ ("insert", s "c"); ("documents", l (List.init 2000 (fun k -> d [ ("_id", i k); ("n", i (k mod 97)) ]))) ]);
      ignore (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", up [ "n"; "_id" ]); ("name", s "n") ] ]) ]);
      let some = d [ ("$match", d [ ("$expr", func "function() { return Math.random() < 0.5 }" []) ]) ] in
      let first = [ d [ ("$sort", up [ "n"; "_id" ]) ]; d [ ("$limit", i 5) ] ] and all = [ group Null (d [ ("$push", s "$_id") ]) ] in
      let facet = d [ ("$facet", d [ ("first", l first); ("all", l all) ]) ] in
      for _ = 1 to 5 do
        let answer = List.hd (batch (run (pipeline [ some; facet ]))) in
        match (get "first" answer, get "all.0.r" answer) with
        | Array first, Array all -> check "the first ones are among them" (List.for_all (fun doc -> List.exists (Bson.equal (get "_id" doc)) all) first)
        | _ -> fail (Bson.to_string answer)
      done)

let map_reduce ?(map = "function() { emit(this.g, this.n) }") ?(reduce = "function(k, all) { return Array.sum(all) }") ?(out = d [ ("inline", i 1) ]) more =
  [ ("mapReduce", s "c"); ("map", s map); ("reduce", s reduce); ("out", out) ] @ more

let%test_unit "a mapReduce of many documents is what a $group makes of them" =
  with_functions @@ fun () ->
  with_client (fun _ run ->
      let n = 5_003 in
      let doc k = d [ ("_id", i k); ("n", i k); ("g", i (if k < 4_000 then 0 else k mod 7)) ] in
      ignore (run [ ("insert", s "c"); ("documents", l (List.init n doc)) ]);
      let kept () = l (batch (run [ ("find", s "sums"); ("sort", d [ ("_id", i 1) ]) ])) in
      let sums e = l (batch (run (pipeline [ d [ ("$group", d [ ("_id", s "$g"); ("value", d [ ("$sum", e) ]) ]) ]; d [ ("$sort", d [ ("_id", i 1) ]) ] ]))) in
      let same what e =
        let double : Bson.t -> Bson.t = function Document [ id; (_, v) ] -> d [ id; ("value", Float (Option.get (Bson.as_float v))) ] | v -> v in
        let expected = match sums e with Array all -> Bson.Array (List.map double all) | v -> v in
        check_eq what ~show:Bson.to_string ~equal:Bson.equal ~expected ~got:(kept ())
      in
      is "where it is" "result" (s "sums") (run (map_reduce ~out:(s "sums") []));
      same "each group" (s "$n");
      ignore (run (map_reduce ~out:(d [ ("reduce", s "sums") ]) []));
      same "and once more on top of that" (d [ ("$multiply", l [ s "$n"; i 2 ]) ]);
      refused 8 (fun () -> run (map_reduce ~map:"function() { emit(this.g, 1); if (this._id > 5000) throw 5 }" ~out:(s "sums") []));
      same "one that fails leaves what was there" (d [ ("$multiply", l [ s "$n"; i 2 ]) ]))

let%test_unit "a mapReduce ends in time, with what memory it may have" =
  with_ten (fun _ run where ->
      let limited = [ ("maxTimeMS", i 30) ] and endless = "function() { while (true) {} }" in
      refused 50 (fun () -> run (map_reduce ~map:endless limited));
      refused 50 (fun () -> run (map_reduce ~reduce:endless limited));
      refused 50 (fun () -> run (map_reduce (("finalize", s endless) :: limited)));
      refused 50 (fun () -> run (map_reduce ~map:endless ~out:(s "x") limited));
      refused 31292 (fun () -> run (map_reduce ~map:"function() { let big = 'x'.repeat(1 << 20); while (true) emit(1, big) }" []));
      refused 139 (fun () -> run (map_reduce ~map:"function() { let all = []; while (true) all.push([all]) }" []));
      refused 9712400 (fun () -> run (map_reduce ~reduce:"function() { emit(1, 1) }" []));
      is_right where)

let%test_unit "who only reads may have a mapReduce that writes nothing" =
  with_functions @@ fun () ->
  Test_users.with_logins (fun connect ->
      let may = Test_users.may and may_not = Test_users.may_not in
      may "the first" (connect ()) ~db:"admin" Test_users.root;
      let boss = connect ~login:("boss", "sesame") () in
      may "documents" boss ~db:"shop" Test_users.insert;
      let user name role = [ ("createUser", s name); ("pwd", s "c"); ("roles", l [ d [ ("role", s role); ("db", s "shop") ] ]) ] in
      may "a reader" boss ~db:"admin" (user "reader" "read");
      may "a writer" boss ~db:"admin" (user "writer" "readWrite");
      let reader = connect ~login:("reader", "c") () and writer = connect ~login:("writer", "c") () in
      may "in the answer" reader ~db:"shop" (map_reduce []);
      List.iter (fun out -> may_not "into a collection" reader ~db:"shop" (map_reduce ~out [])) [ s "o"; d [ ("merge", s "o") ]; d [ ("reduce", s "o") ] ];
      may "into one" writer ~db:"shop" (map_reduce ~out:(s "o") []);
      may_not "into another database" writer ~db:"shop" (map_reduce ~out:(d [ ("replace", s "o"); ("db", s "other") ]) []);
      may_not "from another database" reader ~db:"other" (map_reduce []))

(* A matcher that several fibers share, as the writes that an observer hears of do. *)
let%test_unit "one that has stopped for others is not in their way" =
  with_functions @@ fun () ->
  let slow = "var n = this.n, end = Date.now() + 2; while (Date.now() < end); return n === this.n && n > 5" in
  let matcher = Query.Matcher.compile ~vars:(Query.Vars.scripted Query.Vars.none) (d [ ("$where", s slow) ]) in
  let asks n = Query.Matcher.matches matcher (d [ ("n", i n) ]) and before = !Query.Pace.make_room and asked = ref 0 and right = ref 0 in
  Fun.protect ~finally:(fun () -> Query.Pace.make_room := before) @@ fun () ->
  (Query.Pace.make_room := fun () -> if !asked < 3 then begin incr asked; if asks 6 then incr right end);
  check "the first one" (asks 7);
  check_eq "and those meanwhile" ~expected:3 ~got:!right;
  check "one that is not found" (not (asks 5))

let%test_unit "in memory and on the disk it is the same" =
  with_ten (fun _ _ where ->
      let docs = List.init 10 (fun n -> d [ ("_id", i n); ("n", i (n * n)); ("l", l [ i n ]) ]) in
      List.iter
        (fun text ->
          let matcher = Query.Matcher.compile ~vars:(Query.Vars.scripted Query.Vars.none) (d [ ("$where", s text) ]) in
          let here = l (List.filter_map (fun doc -> if Query.Matcher.matches matcher doc then Bson.get doc "_id" else None) docs) in
          check_eq text ~show:Bson.to_string ~equal:Bson.equal ~expected:here ~got:(where text))
        [ "this.n > 5"; "this.l[0] % 2"; "Object.keys(this).length === 3 && obj._id === this._id && this.n % 2"; "this.n = 7; obj.n !== 7 && this.n === 7";
          "false" ])

(* ---- documents as they lie in a file, where anything can be wrong with them ------------------------------------------------ *)

(* These bytes end where the memory does that may be read. *)
let at_the_end =
  let page = 65536 in
  let memory =
    lazy
      (let name = Filename.temp_file "burrow" "" in
       let file = Unix.openfile name [ O_RDWR ] 0o600 in
       Unix.unlink name;
       Unix.ftruncate file (2 * page);
       let all = Bigarray.array1_of_genarray (Unix.map_file file Char C_layout true [| 2 * page |]) in
       Unix.ftruncate file page;
       all)
  in
  fun bytes f ->
    let all = Lazy.force memory and size = String.length bytes in
    String.iteri (fun i c -> all.{page - size + i} <- c) bytes;
    f ~at:(Nativeint.to_int (Obj.raw_field (Obj.repr all) 1) + page - size) ~size

(* one that looks at all fields, and one that writes them as they are *)
let readers () =
  let machine = (Option.get !Query.Script.library) ~scope:[] ~stored:[] in
  List.map machine.condition [ "tojson(this); true"; "Object.bsonsize({d: this}) > 0" ]

let%test_unit "code with a scope whose lengths cannot be right" =
  with_functions @@ fun () ->
  let code all text = By_hand.(document [ element 0x0f "c" (int32 all ^ int32 text ^ "x\000" ^ document []); element 0x03 "d" (document []) ]) in
  let readers = readers () in
  let ask bytes (c : Query.Script.condition) = at_the_end bytes c.holds_at in
  check "one that is right" (List.for_all (ask (code 15 2)) readers);
  let wrong = [ (15, 0); (15, 3); (15, 0x7ffffff0); (15, 0xffffffff); (13, 2); (4, 2); (0, 2); (16, 2); (0xffffffff, 2) ] in
  List.iter (fun (all, text) -> List.iter (fun c -> refused 22 (fun () -> ask (code all text) c)) readers) wrong

let%test_unit "a damaged document is read or refused, and nothing behind it is touched" =
  with_functions @@ fun () ->
  let readers = readers () in
  let any = Random.State.int (Random.State.make [| 20261224 |]) in
  let all : Bson.t list =
    [
      Int 5; Int64 5L; Float 5.5; Bool true; Null; Min_key; Date 5L; String "text"; Symbol "text"; Decimal128 "1.10"; Bson.oid (String.make 24 'a');
      Array [ Int 1; String "x"; Array [] ]; d [ ("x", Null); ("y", d []) ]; Timestamp { t = 5; i = 1 }; Binary { subtype = 0; data = "abc" };
      Binary { subtype = 2; data = "abc" }; Regex { pattern = "x"; options = "i" }; Code "function() {}"; Code_with_scope ("x", [ ("x", Int 1) ]);
    ]
  in
  for _ = 1 to 20_000 do
    let bytes = Bytes.of_string (Codec.encode (d (List.init 5 (fun i -> (string_of_int i, List.nth all (any (List.length all))))))) in
    for _ = 0 to any 3 do
      Bytes.set bytes (4 + any (Bytes.length bytes - 4)) (Char.chr (match any 3 with 0 -> 0 | 1 -> 255 | _ -> any 256))
    done;
    let read (c : Query.Script.condition) =
      match at_the_end (Bytes.to_string bytes) c.holds_at with (_ : bool) -> () | exception Query.Refused.Refused ((2 | 22 | 139), _) -> ()
    in
    List.iter read readers
  done
