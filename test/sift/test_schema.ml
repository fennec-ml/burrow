open Burrow_sift

type t = { id : string; title : string; tags : string list; note : string option }

let codec =
  Sift.(
    record (fun id title tags note -> { id; title; tags; note })
    |> field doc_id (fun x -> x.id)
    |> field (req "title" (min_len 3 (max_len 9 string))) (fun x -> x.title)
    |> field (opt_list "tags" (slug string)) (fun x -> x.tags)
    |> field (opt "note" string) (fun x -> x.note)
    |> seal)

let at codec path = List.fold_left (fun found key -> Option.bind found (fun d -> Bson.get d key)) (Bson.get (Schema.validator codec) "$jsonSchema") path

let%test "a record: what has to be there, and the rules of each field" =
  let equal what path expected = Hunt_unit.check_eq what ~expected ~got:(at codec path) in
  equal "required" [ "required" ] (Some (Bson.array [ Bson.str "_id"; Bson.str "title" ]));
  equal "title" [ "properties"; "title" ] (Some (Bson.doc [ ("minLength", Bson.int 3); ("maxLength", Bson.int 9); ("bsonType", Bson.str "string") ]));
  equal "an option is what is in it" [ "properties"; "note"; "bsonType" ] (Some (Bson.str "string"));
  equal "others may be there" [ "additionalProperties" ] None;
  at codec [ "properties"; "tags"; "items"; "pattern" ] <> None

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

let%test "each declared collection is known, in their order" =
  let first = Collection.v "schema_first" codec and second = Collection.v "schema_second" codec in
  let names = List.map (fun (Collection.Declared c) -> Collection.name c) (Collection.declared ()) in
  List.filter (String.starts_with ~prefix:"schema_") names = [ Collection.name first; Collection.name second ]
