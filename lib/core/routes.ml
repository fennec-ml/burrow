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
