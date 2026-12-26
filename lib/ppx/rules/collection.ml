open Ppxlib

let expand ~loc tds name =
  match tds with
  | [ ({ ptype_kind = Ptype_record labels; ptype_name = { txt = "t"; _ }; _ } as td) ] ->
    Model.model_core ~loc td labels
    @ [ [%stri let collection = Burrow_sift.Collection.v [%e Ast_builder.Default.estring ~loc name] codec] ]
  | _ -> Location.raise_errorf ~loc "a collection is one record type named t"

let deriver expand =
  Deriving.add "collection"
    ~str_type_decl:
      (Deriving.Generator.V2.make
         Deriving.Args.(empty +> arg "name" (Ast_pattern.estring __))
         (fun ~ctxt (_, tds) name ->
           let loc = Expansion_context.Deriver.derived_item_loc ctxt in
           match name with
           | Some name -> expand ~loc tds name
           | None -> Location.raise_errorf ~loc "a collection has a name: [@@deriving collection ~name:\"tasks\"]"))
