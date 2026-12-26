(* The part of a type that a database can enforce by itself, for whoever else writes to it. *)

let doc = Bson.doc
let str = Bson.str

let apply_hint (h : Sift.hint) (kvs : (string * Bson.t) list) : (string * Bson.t) list =
  match h with
  | Sift.H_none -> kvs
  | H_min_len n -> ("minLength", Bson.int n) :: kvs
  | H_max_len n -> ("maxLength", Bson.int n) :: kvs
  | H_pattern p -> ("pattern", str p) :: kvs
  | H_enum vs -> ("enum", Bson.Array (List.map str vs)) :: kvs
  | H_min x -> ("minimum", Bson.Float x) :: kvs
  | H_max x -> ("maximum", Bson.Float x) :: kvs
  | H_multiple_of x -> ("multipleOf", Bson.Float x) :: kvs
  | H_min_items n -> ("minItems", Bson.int n) :: kvs
  | H_max_items n -> ("maxItems", Bson.int n) :: kvs
  | H_unique_items -> ("uniqueItems", Bson.Bool true) :: kvs

let bson_type names =
  match names with [ one ] -> ("bsonType", str one) | many -> ("bsonType", Bson.Array (List.map str many))

let rec render (v : Sift.view) : (string * Bson.t) list =
  match v with
  | Sift.V_string -> [ bson_type [ "string" ] ]
  | V_int -> [ bson_type [ "int"; "long"; "double" ] ] (* a driver may have written any of them *)
  | V_float -> [ bson_type [ "double"; "int"; "long" ] ]
  | V_bool -> [ bson_type [ "bool" ] ]
  | V_date -> [ bson_type [ "date" ] ]
  | V_id -> [ bson_type [ "objectId"; "string" ] ]
  | V_bson -> []
  | V_unit -> [ bson_type [ "null" ] ]
  | V_list el -> [ bson_type [ "array" ]; ("items", doc (render_inside el)) ]
  | V_option el -> render el (* optionality = absence from [required], not a type union *)
  | V_map el -> [ bson_type [ "object" ]; ("additionalProperties", doc (render_inside el)) ]
  | V_check (h, inner) -> apply_hint h (render inner)
  | V_obj fields -> render_obj fields
  | V_variant (tag, cases) ->
      [ ("oneOf",
         Bson.Array
           (List.map
              (fun (name, fields) ->
                let case_fields = (tag, true, Sift.V_check (Sift.H_enum [ name ], Sift.V_string)) :: fields in
                doc (render_obj case_fields))
              cases)) ]

(* in a list or a map a None cannot be left out: it is null there *)
and render_inside = function
  | Sift.V_option el -> [ ("anyOf", Bson.Array [ doc [ bson_type [ "null" ] ]; doc (render el) ]) ]
  | v -> render v

and render_obj fields =
  let required =
    List.filter_map (fun (n, req, _) -> if req then Some (str n) else None) fields
  in
  let properties = List.map (fun (n, _, fv) -> (n, doc (render fv))) fields in
  bson_type [ "object" ]
  :: (("properties", doc properties)
     :: (if required = [] then [] else [ ("required", Bson.Array required) ]))

let of_view view = doc (render view)

let validator codec = doc [ ("$jsonSchema", of_view (Sift.view codec)) ]

let%fixture at codec path = List.fold_left (fun found key -> Option.bind found (fun d -> Bson.get d key)) (Bson.get (validator codec) "$jsonSchema") path

let%test "a variant is one of its cases, which are told apart by the tag" =
  let codec =
    Sift.(
      variant ~tag:"kind"
        [ case "fixed" (record Fun.id |> field (req "amount" float) Fun.id) ~inj:Option.some ~proj:Fun.id;
          case "free" (record 0.) ~inj:(fun _ -> None) ~proj:(function None -> Some 0. | Some _ -> None) ])
  in
  match at codec [ "oneOf" ] with
  | Some (Array [ fixed; free ]) ->
    let kind d = Option.bind (Bson.get d "properties") (fun p -> Option.bind (Bson.get p "kind") (fun k -> Bson.get k "enum")) in
    kind fixed = Some (Bson.array [ Bson.str "fixed" ]) && kind free = Some (Bson.array [ Bson.str "free" ])
  | _ -> false

let%test "a map, and a None in a list, which is null there" =
  at Sift.(str_map (non_empty string)) [ "additionalProperties"; "minLength" ] = Some (Bson.int 1)
  && (match at Sift.(list (option (enum [ ("x", 1) ]))) [ "items"; "anyOf" ] with
     | Some (Array [ nothing; it ]) -> Bson.get nothing "bsonType" = Some (Bson.str "null") && Bson.get it "enum" = Some (Bson.array [ Bson.str "x" ])
     | _ -> false)
