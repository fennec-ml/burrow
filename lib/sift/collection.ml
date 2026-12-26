type 'a t = { name : string; codec : 'a Sift.t; mutable indexes : Index.t list }
type declared = Declared : _ t -> declared

let all = ref []
let declared () = List.rev !all

let v ?(indexes = []) name codec =
  let c = { name; codec; indexes } in
  all := Declared c :: !all;
  c

let name c = c.name
let codec c = c.codec
let indexes c = c.indexes
let index c more = c.indexes <- List.fold_left (fun known i -> if List.mem i known then known else known @ [ i ]) c.indexes more
let validator c = Schema.validator c.codec

type%fixture draft = { id : string; title : string; tags : string list; note : string option }

let%fixture codec_of_schema () =
  Sift.(
    record (fun id title tags note -> { id; title; tags; note })
    |> field doc_id (fun x -> x.id)
    |> field (req "title" (min_len 3 (max_len 9 string))) (fun x -> x.title)
    |> field (opt_list "tags" (slug string)) (fun x -> x.tags)
    |> field (opt "note" string) (fun x -> x.note)
    |> seal)

let%fixture at codec path = List.fold_left (fun found key -> Option.bind found (fun d -> Bson.get d key)) (Bson.get (Schema.validator codec) "$jsonSchema") path

let%test "a record: what has to be there, and the rules of each field" =
  let equal what path expected = Hunt_unit.check_eq what ~expected ~got:(at (codec_of_schema ()) path) in
  equal "required" [ "required" ] (Some (Bson.array [ Bson.str "_id"; Bson.str "title" ]));
  equal "title" [ "properties"; "title" ] (Some (Bson.doc [ ("minLength", Bson.int 3); ("maxLength", Bson.int 9); ("bsonType", Bson.str "string") ]));
  equal "an option is what is in it" [ "properties"; "note"; "bsonType" ] (Some (Bson.str "string"));
  equal "others may be there" [ "additionalProperties" ] None;
  at (codec_of_schema ()) [ "properties"; "tags"; "items"; "pattern" ] <> None

let%test "each declared collection is known, in their order" =
  let first = v "schema_first" (codec_of_schema ()) and second = v "schema_second" (codec_of_schema ()) in
  let names = List.map (fun (Declared c) -> name c) (declared ()) in
  List.filter (String.starts_with ~prefix:"schema_") names = [ name first; name second ]
