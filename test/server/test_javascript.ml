(* Functions in JavaScript, see lib/javascript. What they give is in conformance/javascript.txt, and here is what they must not do. *)
open Support

let with_functions f =
  let before = !Query.Script.library in
  Burrow_javascript.install ();
  Fun.protect ~finally:(fun () -> Query.Script.library := before) f

(* without what an engine says of a text that is no JavaScript *)
let alike answer =
  let part = "SyntaxError: " in
  let n = String.length part in
  let rec go at = if at + n > String.length answer then answer else if String.sub answer at n = part then String.sub answer 0 at else go (at + 1) in
  go 0

let%test_unit "as a real mongod answers" = with_functions (fun () -> as_recorded ~alike "javascript")

let%test_unit "without the library there are none" =
  with_client (fun _ run ->
      let where v = [ ("find", s "c"); ("filter", d [ ("$where", v) ]) ] in
      refused 6108304 (fun () -> run (where (s "true")));
      refused 2 (fun () -> run (where (s ""))))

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
      let none = "require process module std os bjson db load fetch Worker WebAssembly Atomics SharedArrayBuffer setTimeout native" in
      let is_none = "name => typeof globalThis[name] === 'undefined' && new Function('return typeof ' + name)() === 'undefined'" in
      let found = where (Printf.sprintf "'%s'.split(' ').every(%s)" none is_none) in
      check_eq "none of these is there" ~expected:10 ~got:(match found with Array found -> List.length found | _ -> 0);
      refused 139 (fun () -> where "import 'std'");
      check "nor behind a promise" (where "globalThis.got = 0; import('std').then(() => { got = 1 }, () => { got = 2 }); this._id === 0 || got === 2" <> l []);
      refused 2 (fun () -> where "if (!globalThis.kept) kept = this; kept.n >= 0"))

let%test_unit "each document is a new one" =
  with_ten (fun _ _ where ->
      let all what text = check_eq what ~expected:10 ~got:(match where text with Array found -> List.length found | _ -> 0) in
      all "it has the prototype that it should have" "var was = Object.getPrototypeOf(this); Object.setPrototypeOf(this, null); return 'hasOwnProperty' in was";
      all "it can be changed" "var could = Object.isExtensible(this); Object.freeze(this); Object.preventExtensions(obj); return could";
      all "nobody has seen it" "if (!globalThis.seen) seen = new WeakSet(); var was = seen.has(this) || seen.has(obj); seen.add(this).add(obj); return !was";
      all "it has no other fields" "var was = 'x' in this; this.x = 1; delete this.n; return !was && 'n' in obj")

(* The time that one takes beyond what it has is for machines that are not the fastest. *)
let%test_unit "whatever it is, there is an answer in time, and the next one is right" =
  with_ten (fun _ run where ->
      let is_question line = line <> "" && line.[0] <> '#' in
      let ask text =
        let began = Unix.gettimeofday () in
        (match run [ ("find", s "c"); ("filter", d [ ("$where", s text) ]); ("maxTimeMS", i 30); ("limit", i 1) ] with
         | _ -> ()
         | exception Query.Refused.Refused ((50 | 139 | 8 | 2), _) -> ());
        let took = Unix.gettimeofday () -. began in
        if took > 2. then fail (Printf.sprintf "%.1f s: %s" took text)
      in
      List.iter ask (List.filter is_question (String.split_on_char '\n' (In_channel.with_open_bin "hostile.txt" In_channel.input_all)));
      is_right where)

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
