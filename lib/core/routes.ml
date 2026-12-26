open Query
module Values = Hashtbl.Make (Bson)
module Numbers = Map.Make (Int)

type 'a group = { mutable members : 'a Numbers.t; mutable count : int }

(* those that ask for a value of one field, by the same collation. [nested] of these values are documents or arrays, which take time to
   look up *)
type 'a column = { path : Path.t; collation : Collation.t option; values : 'a group Values.t; mutable nested : int }

type key = { name : string; collation : Collation.t option; value : Bson.t  (** as that has it *) }
type 'a route = { number : int; keys : key list (* none, if every document finds it *) }
type 'a t = { columns : (string * Bson.t option, 'a column) Hashtbl.t; mutable others : 'a Numbers.t; mutable next : int }

let create () = { columns = Hashtbl.create 8; others = Numbers.empty; next = 0 }
let is_nested : Bson.t -> bool = function Document _ | Array _ -> true | _ -> false
let column key = (key.name, Option.map Collation.to_bson key.collation)

(* ---- what a selector asks for ------------------------------------------------------------------------ *)

let compare_keys a b = match String.compare a.name b.name with 0 -> Bson.compare a.value b.value | c -> c

(* a field that is not there is null too, and no value leads to it *)
let of_field name (condition : Selector.condition) =
  let _, collation = Selector.written condition in
  match Selector.values ?collation condition with
  | Some values when not (List.mem Bson.Null values) -> Some (List.map (fun value -> { name; collation; value }) values)
  | _ -> None

(* The keys of which a matching document has at least one. There can be several ways to choose them, and [better] is one that
   says which. *)
let rec keys ~better (node : Selector.node) =
  match node with
  | Field (path, Element { inner = Within test; _ }) -> of_test ~better (path ^ ".") test
  | Field (path, condition) -> of_field path condition
  | And nodes -> best ~better (List.map (keys ~better) nodes)
  | Or (_ :: _ as nodes) -> each (List.map (keys ~better) nodes)
  | Doc { known = Some node; _ } -> keys ~better node
  | _ -> None

and of_test ~better prefix (test : Selector.test) =
  match test with
  | At { path; condition; _ } -> of_field (prefix ^ Path.to_string path) condition
  | All tests -> best ~better (List.map (of_test ~better prefix) tests)
  | Any (_ :: _ as tests) -> each (List.map (of_test ~better prefix) tests)
  | _ -> None

and best ~better ways = List.fold_left (fun best way -> match (best, way) with Some a, Some b -> Some (if better b a then b else a) | None, way -> way | _ -> best) None ways
and each ways = if List.mem None ways then None else Some (List.sort_uniq compare_keys (List.concat_map Option.get ways))

(* ---- the table ------------------------------------------------------------------------------------------ *)

let asked t key =
  match Hashtbl.find_opt t.columns (column key) with
  | None -> (0, 1)
  | Some column -> ((match Values.find_opt column.values key.value with Some group -> group.count | None -> 0), 0)

(* how many others there are, and then how many fields more have to be looked at in every document *)
let price t keys = List.fold_left (fun (others, fields) key -> let o, f = asked t key in (others + o, fields + f)) (0, 0) keys
let better t a b = compare (price t a) (price t b) < 0

let enter t number x key =
  let place = column key in
  let column =
    match Hashtbl.find_opt t.columns place with
    | Some column -> column
    | None ->
      let column = { path = Path.parse key.name; collation = key.collation; values = Values.create 16; nested = 0 } in
      Hashtbl.replace t.columns place column;
      column
  in
  if is_nested key.value then column.nested <- column.nested + 1;
  match Values.find_opt column.values key.value with
  | Some group -> group.members <- Numbers.add number x group.members; group.count <- group.count + 1
  | None -> Values.replace column.values key.value { members = Numbers.singleton number x; count = 1 }

let add t selector x =
  let number = t.next in
  t.next <- number + 1;
  match keys ~better:(better t) (Matcher.simplified selector) with
  | None -> t.others <- Numbers.add number x t.others; { number; keys = [] }
  | Some keys -> List.iter (enter t number x) keys; { number; keys }

let leave t number key =
  let place = column key in
  let column = Hashtbl.find t.columns place in
  let group = Values.find column.values key.value in
  if is_nested key.value then column.nested <- column.nested - 1;
  group.members <- Numbers.remove number group.members;
  group.count <- group.count - 1;
  if group.count = 0 then Values.remove column.values key.value;
  if Values.length column.values = 0 then Hashtbl.remove t.columns place

let remove t { number; keys } =
  t.others <- Numbers.remove number t.others;
  List.iter (leave t number) keys

let is_empty t = Numbers.is_empty t.others && Hashtbl.fold (fun _ _ _ -> false) t.columns true

let iter f t =
  let all members = Numbers.iter (fun _ x -> f x) members in
  all t.others;
  Hashtbl.iter (fun _ column -> Values.iter (fun _ group -> all group.members) column.values) t.columns

(* walked as the matcher does it, which offers each value that a condition could be about *)
let find t docs f =
  let all members = Numbers.iter (fun _ x -> f x) members in
  let look (column : _ column) value =
    (if column.nested > 0 || not (is_nested value) then
       match Values.find_opt column.values (Collation.value column.collation value) with Some group -> all group.members | None -> ());
    false
  in
  all t.others;
  Hashtbl.iter (fun _ column -> List.iter (fun doc -> ignore (Path.exists column.path ~open_last:true ~missing:false (look column) doc)) docs) t.columns

let%fixture compile fields = Matcher.compile (Bson.doc fields)

let%fixture found routes docs =
  let all = ref [] in
  find routes (List.map Bson.doc docs) (fun x -> all := x :: !all);
  List.sort_uniq compare !all

let%fixture table selectors =
  let routes = create () in
  List.iteri (fun n selector -> ignore (add routes (compile selector) n)) selectors;
  routes

let%fixture finds selectors doc expected = Hunt_unit.check_eq (Bson.to_string (Bson.doc doc)) ~expected ~got:(found (table selectors) [ doc ])

let%test_unit "by the value of a field" =
  let rooms = [ [ ("room", Bson.str "a") ]; [ ("room", Bson.str "b") ]; [ ("room", Bson.doc [ ("$in", Bson.array [ Bson.str "b"; Bson.str "c" ]) ]) ]; [ ("n", Bson.int 1) ]; [ ("a.b", Bson.int 1) ] ] in
  finds rooms [ ("room", Bson.str "a") ] [ 0 ];
  finds rooms [ ("room", Bson.str "b") ] [ 1; 2 ];
  finds rooms [ ("room", Bson.array [ Bson.str "c"; Bson.str "a" ]) ] [ 0; 2 ];
  finds rooms [ ("n", Bson.float 1.) ] [ 3 ];
  finds rooms [ ("a", Bson.array [ Bson.doc [ ("b", Bson.int 2) ]; Bson.doc [ ("b", Bson.int 1) ] ]) ] [ 4 ];
  finds rooms [ ("x", Bson.int 1) ] []

let%test_unit "those that ask for no value are always found" =
  let all = [ []; [ ("n", Bson.doc [ ("$gt", Bson.int 1) ]) ]; [ ("gone", Bson.Null) ]; [ ("$nor", Bson.array [ Bson.doc [ ("a", Bson.int 1) ] ]) ]; [ ("a", Bson.int 1) ] ] in
  finds all [ ("n", Bson.int 0) ] [ 0; 1; 2; 3 ];
  finds all [ ("a", Bson.int 1) ] [ 0; 1; 2; 3; 4 ]

let%test_unit "one part of an and is enough, of an or it takes all" =
  let mine = Bson.doc [ ("owner", Bson.str "me") ] and shared = Bson.doc [ ("members", Bson.doc [ ("$elemMatch", Bson.doc [ ("id", Bson.str "me"); ("active", Bson.bool true) ]) ]) ] in
  let open_ = ("archived", Bson.bool false) in
  let boards = [ [ open_; ("$or", Bson.array [ mine; shared ]) ]; [ ("$or", Bson.array [ mine; Bson.doc [ ("n", Bson.doc [ ("$gt", Bson.int 1) ]) ] ]) ] ] in
  let routes = table (List.init 5 (fun _ -> [ open_ ]) @ boards) in
  let only doc = List.filter (fun n -> n >= 5) (found routes [ open_ :: doc ]) in
  Hunt_unit.check_eq "mine" ~expected:[ 5; 6 ] ~got:(only [ ("owner", Bson.str "me") ]);
  Hunt_unit.check_eq "shared" ~expected:[ 5; 6 ] ~got:(only [ ("members", Bson.array [ Bson.doc [ ("id", Bson.str "you") ]; Bson.doc [ ("id", Bson.str "me") ] ]) ]);
  Hunt_unit.check_eq "of others" ~expected:[ 6 ] ~got:(only [ ("owner", Bson.str "you") ])

let%test_unit "under the value that the fewest ask for" =
  let routes = table (List.init 1000 (fun n -> [ ("kind", Bson.str "message"); ("room", Bson.int n) ])) in
  let here = found routes [ [ ("kind", Bson.str "message"); ("room", Bson.int 7) ] ] in
  Hunt_unit.check "found" (List.mem 7 here);
  Hunt_unit.check "with one other at most" (List.length here <= 2)

let%test_unit "whole documents and arrays are values too" =
  let whole = [ [ ("at", Bson.doc [ ("x", Bson.int 1); ("y", Bson.int 2) ]) ]; [ ("tags", Bson.array [ Bson.int 1; Bson.int 2 ]) ] ] in
  finds whole [ ("at", Bson.doc [ ("x", Bson.int 1); ("y", Bson.int 2) ]) ] [ 0 ];
  finds whole [ ("tags", Bson.array [ Bson.int 1; Bson.int 2 ]) ] [ 1 ];
  finds whole [ ("tags", Bson.array [ Bson.array [ Bson.int 1; Bson.int 2 ] ]) ] [ 1 ]

let%test_unit "whoever is taken out is not found, and leaves nothing" =
  let routes = create () in
  let add fields x = add routes (compile fields) x in
  let same = [ ("$or", Bson.array [ Bson.doc [ ("a", Bson.int 1); ("b", Bson.doc [ ("$gt", Bson.int 0) ]) ]; Bson.doc [ ("a", Bson.int 1); ("c", Bson.doc [ ("$gt", Bson.int 0) ]) ] ]) ] in
  let one = add same 1 and two = add [ ("a", Bson.int 1) ] 2 and three = add [] 3 in
  Hunt_unit.check_eq "all" ~expected:[ 1; 2; 3 ] ~got:(found routes [ [ ("a", Bson.int 1) ] ]);
  remove routes one;
  Hunt_unit.check_eq "without the first" ~expected:[ 2; 3 ] ~got:(found routes [ [ ("a", Bson.int 1) ] ]);
  remove routes two;
  remove routes three;
  Hunt_unit.check_eq "none" ~expected:[] ~got:(found routes [ [ ("a", Bson.int 1) ] ])

let%test_unit "whatever matches is found [budget 300ms: selectors and documents by chance]" =
  let random = Random.State.make [| 7 |] in
  let pick options = List.nth options (Random.State.int random (List.length options)) in
  let value () = pick [ Bson.int 1; Bson.int 2; Bson.str "x"; Bson.float 1.; Bson.Null; Bson.array [ Bson.int 1; Bson.str "x" ]; Bson.array []; Bson.doc [ ("a", Bson.int 1) ] ] in
  let rec doc depth =
    Bson.doc (List.filter_map (fun name -> if Random.State.bool random then Some (name, if depth > 0 && Random.State.int random 3 = 0 then pick [ doc (depth - 1); Bson.array [ doc (depth - 1); value () ] ] else value ()) else None) [ "a"; "b"; "c" ])
  in
  let rec selector depth =
    let field () = pick [ "a"; "b"; "a.b"; "a.b.c"; "a.0"; "c.a" ] in
    let condition () =
      match Random.State.int random 6 with
      | 0 -> Bson.doc [ ("$in", Bson.array [ value (); value () ]) ]
      | 1 -> Bson.doc [ ("$gt", Bson.int 1) ]
      | 2 -> Bson.doc [ ("$elemMatch", Bson.doc [ (pick [ "a"; "b" ], value ()) ]) ]
      | 3 -> Bson.doc [ ("$ne", value ()) ]
      | _ -> value ()
    in
    match Random.State.int random (if depth = 0 then 2 else 4) with
    | 2 -> Bson.doc [ ("$or", Bson.array [ selector (depth - 1); selector (depth - 1) ]) ]
    | 3 -> Bson.doc [ ("$and", Bson.array [ selector (depth - 1); selector (depth - 1) ]) ]
    | _ -> Bson.doc (List.sort_uniq (fun (a, _) (b, _) -> compare a b) [ (field (), condition ()); (field (), condition ()) ])
  in
  let selectors = Array.init 300 (fun _ -> Matcher.compile (selector 2)) in
  let routes = create () in
  Array.iteri (fun n m -> ignore (add routes m n)) selectors;
  let asked = ref 0 and matching = ref 0 in
  for _ = 1 to 2000 do
    let doc = doc 2 in
    let here = Hashtbl.create 64 in
    find routes [ doc ] (fun n -> Hashtbl.replace here n ());
    asked := !asked + Hashtbl.length here;
    Array.iteri
      (fun n m ->
        if Matcher.matches m doc then begin
          incr matching;
          if not (Hashtbl.mem here n) then Hunt_unit.check (Printf.sprintf "%s finds %s" (Bson.to_string doc) (Bson.to_string (Matcher.source m))) false
        end)
      selectors
  done;
  Hunt_unit.check "and it is not all of them" (!matching > 0 && !asked < 300 * 2000 / 2)
