module Names = Map.Make (String)

type known = There | Before | Lost
type t = {
  named : Bson.t ref Names.t;
  fixed : bool;
  collation : Collation.t option;
  said : bool;
  meta : (string * known) list;
  scripts : Script.t option;
  conditions : bool;
}

let none = { named = Names.empty; fixed = false; collation = None; said = false; meta = []; scripts = None; conditions = false }
let scripted ?(scripts = Script.make ()) t = { t with scripts = Some scripts; conditions = true }

let collated spec t =
  match spec with None | Some (Bson.Document []) -> t | Some spec -> { t with collation = Collation.of_bson spec; said = true }

let and_ ?(fixed = false) named t = { t with named = List.fold_left (fun all (name, v) -> Names.add name v all) t.named named; fixed }
let make ?collation named = and_ named (collated collation none)
let within usual t = if t.said || Option.is_none usual then t else { t with collation = usual }
let find t name = Names.find_opt name t.named

let%fixture name k = Printf.sprintf "f%d" k

(* a few and many, on both sides of where a table is made *)
let%fixture sizes = [ 1; 15; 16; 17; 40; 600 ]

let%fixture each f = List.iter (fun n -> f n (Printf.sprintf " (%d)" n)) sizes

let%test_unit "variables, of which the last one of a name counts" =
  each (fun n what ->
      let vars = make (List.init (2 * n) (fun k -> (name (k mod n), ref (Bson.int k)))) in
      Hunt_unit.check ("each" ^ what) (List.for_all (fun k -> Option.map ( ! ) (find vars (name k)) = Some (Bson.int (n + k))) (List.init n Fun.id));
      Hunt_unit.check ("one more" ^ what) (find vars (name n) = None))
