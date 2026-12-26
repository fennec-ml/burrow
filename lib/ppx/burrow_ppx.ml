open Ppxlib
open Burrow_ppx_rules

let _ = Model.deriver_model
let _ = Collection.(deriver expand)
let () = Driver.register_transformation "burrow" ~rules:Queries.rules

(* An attribute that nobody knows would do nothing at all, and nobody would hear of it. So it is a mistake, at its place, with the names that there are. *)
let%fixture told source =
  match Driver.map_structure (Parse.implementation (Lexing.from_string source)) with
  | exception e when Location.Error.of_exn e <> None ->
    let error = Option.get (Location.Error.of_exn e) in
    let at = Location.Error.get_location error in
    Some (String.sub source at.loc_start.pos_cnum (at.loc_end.pos_cnum - at.loc_start.pos_cnum), Location.Error.message error)
  | _ -> None

let%fixture refused source place words =
  match told source with
  | Some (at, message) when at = place && List.for_all (Hunt_unit.contains message) words -> ()
  | Some (at, message) -> Hunt_unit.fail (Printf.sprintf "%s is told at %S: %s" source at message)
  | None -> Hunt_unit.fail (source ^ " is not told")

let%test "what is no attribute of a field, or of another kind of field, is told" =
  refused {|type t = { name : string; [@max_length 30] } [@@deriving model]|} "[@max_length 30]" [ "no [@max_length] for a field"; "[@max_len]"; "[@default]" ];
  refused {|type t = { id : string; mail : string [@unique] } [@@deriving collection ~name:"foxes"]|} "[@unique]" [ "[%index unique name]" ];
  refused {|type t = { tags : (string[@max_len 3]) list } [@@deriving model]|} "[@max_len 3]" [ "belongs to the field" ];
  refused {|type t = { name : string } [@@index name] [@@deriving model]|} "[@@index name]" [ "no [@@index] for a model"; "[%index name]" ];
  refused {|type t = Red | Blue [@title "Sky"] [@@deriving model]|} {|[@title "Sky"]|} [ "[@name]"; "[@label]" ];
  refused {|type t = { id : string; [@trim] } [@@deriving model]|} "id : string; [@trim]" [ "the _id of the document" ];
  refused {|type t = { city : string option; [@default "Oslo"] } [@@deriving model]|} {|city : string option; [@default "Oslo"]|} [ "is an option" ];
  refused {|type t = { name : string; [@max_items 3] } [@@deriving model]|} "name : string; [@max_items 3]" [ "are for a list" ];
  true

let%test "and so is what no model can be made of" =
  let whole source words = match told source with Some (_, message) -> List.for_all (Hunt_unit.contains message) words | None -> false in
  whole {|type t = { of_day : int -> int } [@@deriving model]|} [ "of_day"; "string, int, float" ]
  && whole {|type t = A of int | B [@@deriving model]|} [ "A carries data" ]
  && whole {|type fox = { name : string } [@@deriving model]|} [ "named t" ]
  && whole {|type t = { name : string } [@@deriving collection]|} [ "has a name" ]

let%test "what belongs to the compiler or to another deriver is left alone" =
  let (_ : Deriving.t) = Deriving.add "other" ~str_type_decl:(Deriving.Generator.V2.make_noarg (fun ~ctxt:_ _ -> [])) in
  List.for_all
    (fun source -> told source = None)
    [
      {|type t = { rank : int; [@min 1] [@default 1] [@deprecated "use score"] (** how good *) } [@@deriving model]|};
      {|type t = { rank : int; [@yojson.key "r"] } [@@deriving model]|};
      {|type t = { rank : int; [@printer show_rank] } [@@deriving model, other]|};
    ]
