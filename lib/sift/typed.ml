let notice = ref prerr_endline

(* A document that is left out looks to everybody as if it were not there. So the first one of each kind is told of: one line, and not ten thousand
   for a field that is new in the type. *)
let told : (string * (string list * string) list) list Atomic.t = Atomic.make []

let rec left_out name document (errors : Sift.error list) =
  let known = Atomic.get told in
  let kind = (name, List.map (fun (e : Sift.error) -> (List.filteri (fun i _ -> i = 0) e.path, e.code)) errors) in
  if not (List.mem kind known) then
    if not (Atomic.compare_and_set told known (kind :: known)) then left_out name document errors
    else
      !notice
        (Printf.sprintf "%s: the document %s does not fit its type and is left out wherever it is read, as is each other one like it: %s%s" name
           (match Bson.get document "_id" with Some id -> Bson.to_string id | None -> "without an _id")
           (Sift.errors_to_string errors)
           (if List.for_all (fun (e : Sift.error) -> e.code = "required") errors then
              ". A field that is new in the type needs a [@default …], or to be an option"
            else ""))

module type Store = sig
  type collection

  val insert : collection -> Bson.t -> string
  val insert_many : collection -> Bson.t list -> string list
  val update : collection -> ?multi:bool -> ?upsert:bool -> ?filters:Bson.t list -> ?collation:Bson.t -> Bson.t -> Bson.t -> int
  val remove : ?collation:Bson.t -> collection -> Bson.t -> int
  val find : collection -> Backend.query -> Bson.t list
  val find_one : collection -> Backend.query -> Bson.t option
  val count : ?collation:Bson.t -> collection -> Bson.t -> int
  val distinct : ?collation:Bson.t -> collection -> string -> Bson.t -> Bson.t list
  val aggregate : ?collation:Bson.t -> collection -> Bson.t list -> Bson.t list

  val ensure_index :
    ?partial:Bson.t -> ?expire_after:float -> ?options:(string * Bson.t) list -> ?collation:Bson.t -> ?name:string -> ?unique:bool ->
    ?sparse:bool -> collection -> keys:Bson.t -> unit

  val drop_index : collection -> name:string -> unit
  val index_names : collection -> string list
  val ensure_validator : collection -> Bson.t option -> unit
end

module Make (D : Store) = struct
  type 'a t = { of_ : 'a Collection.t; at : D.collection }

  let over at of_ = { of_; at }
  let collection t = t.at
  let codec t = Collection.codec t.of_

  let prepare ?(failed = fun _ refused -> raise refused) t =
    let trying what f = try f () with refused -> failed what refused in
    let declared = Collection.indexes t.of_ and there = D.index_names t.at in
    List.iter
      (fun i ->
        let name = Index.name i in
        if not (List.mem name there) then
          trying name (fun () ->
              D.ensure_index ?partial:(Index.partial i) ~options:(Index.options i) ~name ~unique:(Index.is_unique i) t.at ~keys:(Index.keys_bson i)))
      declared;
    let is_gone name = Index.is_declared name && not (List.exists (fun i -> Index.name i = name) declared) in
    List.iter (fun name -> if is_gone name then trying name (fun () -> D.drop_index t.at ~name)) there;
    trying "the validator" (fun () -> D.ensure_validator t.at (Some (Collection.validator t.of_)))

  let open_ at of_ =
    let t = over (at (Collection.name of_)) of_ in
    prepare t;
    t

  (* {1 Writing} *)

  let checked t v = match Sift.encode_checked (codec t) v with Ok document -> document | Error errors -> raise (Sift.Invalid errors)

  let fresh t v =
    match checked t v with
    | Bson.Document fields when Bson.field "_id" fields = Some (String "") -> Bson.Document (List.remove_assoc "_id" fields)
    | document -> document

  let telling_taken t write =
    try write () with
    | Refused.Refused (code, why) as refused when code = Refused.duplicate_key -> (
      match Index.taken_in (Collection.indexes t.of_) why with
      | Some field -> raise (Sift.Invalid [ Sift.err ~code:"taken" [ field ] "is already taken" ])
      | None -> raise refused)

  let insert t v =
    let document = fresh t v in
    telling_taken t (fun () -> D.insert t.at document)

  let insert_many t vs =
    let documents = List.map (fresh t) vs in
    telling_taken t (fun () -> D.insert_many t.at documents)

  let create t v =
    let document = fresh t v in
    let id = telling_taken t (fun () -> D.insert t.at document) in
    let stored = if Bson.get document "_id" = None then Bson.Document (("_id", Bson.str id) :: Bson.fields document) else document in
    match Sift.decode (codec t) stored with Ok v -> v | Error errors -> raise (Sift.Invalid errors)

  let update t ?(multi = true) ?(upsert = false) ~where change =
    telling_taken t (fun () -> D.update t.at ~multi ~upsert (Filter.to_bson (Filter.all where)) (Update.to_bson change))

  let save t v =
    let document = checked t v in
    match Bson.get document "_id" with
    | None | Some (String "") -> create t v
    | Some id -> ignore (update t ~multi:false ~upsert:true ~where:[ [ ("_id", id) ] ] (Update.whole (codec t) document)); v

  let selector where = Filter.to_bson (Filter.all where)
  let remove t ~where = D.remove t.at (selector where)

  (* {1 Reading} *)

  let one t decode document =
    match decode document with
    | Ok v -> Some v
    | Error errors -> left_out (Collection.name t.of_) document errors; None

  let read t documents = List.filter_map (one t (Sift.decode (codec t))) documents

  let asked ?fields ?(where = []) ?sort ?skip ?limit () =
    Backend.query ~selector:(selector where) ?sort:(Option.map Sort.to_bson sort) ?skip ?limit ?fields ()

  let query ?where ?sort ?skip ?limit () = asked ?where ?sort ?skip ?limit ()
  let find t ?where ?sort ?skip ?limit () = read t (D.find t.at (query ?where ?sort ?skip ?limit ()))
  let find_one t ?where ?sort () = Option.bind (D.find_one t.at (query ?where ?sort ())) (one t (Sift.decode (codec t)))

  let project t p ?where ?sort ?skip ?limit () =
    List.filter_map (one t (Projection.decode p)) (D.find t.at (asked ~fields:(Projection.to_bson p) ?where ?sort ?skip ?limit ()))

  let count t ?(where = []) () = D.count t.at (selector where)

  let distinct t f ?(where = []) () =
    let key = Sift.field_name f in
    let read v = Result.to_option (Sift.field_get f (Bson.doc [ (key, v) ])) in
    List.filter_map read (D.distinct t.at key (selector where))

  let aggregate t row ?(where = []) stages =
    let matching = if where = [] then [] else [ Bson.doc [ ("$match", selector where) ] ] in
    let read found =
      match Sift.decode row found with
      | Ok v -> v
      | Error errors -> failwith (Printf.sprintf "%s: a row of the pipeline does not fit its type: %s" (Collection.name t.of_) (Sift.errors_to_string errors))
    in
    List.map read (D.aggregate t.at (matching @ stages))
end
