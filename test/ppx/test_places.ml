(* A field in a query keeps the place where it is written, so that the compiler marks the one name that the model does not have, and not the whole query. *)

open Ppxlib

let source =
  {|
let a = [%q one = 1 && (has two "x" || inner.three < 2) && List.mem four [ 4 ]]
let b = [%sort five desc, six]
let c = [%set seven = 7; inner.eight = 8]
let d = [%index unique nine; (ten, desc eleven)]
let e = [%fields twelve; author / thirteen; slice fourteen 3]
|}

let%test "every field of a query keeps its place" =
  let written at = String.sub source at.loc_start.pos_cnum (at.loc_end.pos_cnum - at.loc_start.pos_cnum) in
  let seen = ref [] in
  let collect =
    object
      inherit Ast_traverse.iter as super

      method! longident_loc id =
        (match id.txt with
         | Ldot (path, name) when List.hd (Longident.flatten_exn path) = "Fields" -> seen := (name, written id.loc) :: !seen
         | _ -> ());
        super#longident_loc id
    end
  in
  collect#structure (Driver.map_structure (Parse.implementation (Lexing.from_string source)));
  Hunt_unit.check_eq "told elsewhere" ~expected:[] ~got:(List.filter (fun (name, place) -> name <> place) !seen);
  List.length (List.sort_uniq compare (List.map fst !seen)) = 16
