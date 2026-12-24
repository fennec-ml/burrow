let default_chunk_size = 255 * 1024

module Make (S : Backend.S) = struct
  type t = { files : S.collection; chunks : S.collection; chunk_size : int }

  let index coll name keys ~unique =
    S.ensure_index coll ~name ~keys:(Bson.Document (List.map (fun k -> (k, Bson.Int 1)) keys)) ~unique ~sparse:false

  (* the names and the keys are those that the drivers of MongoDB make *)
  let bucket ?(name = "fs") ?(chunk_size = default_chunk_size) open_ =
    if chunk_size < 1 then invalid_arg "Gridfs.bucket: chunk_size";
    let files = open_ (name ^ ".files") and chunks = open_ (name ^ ".chunks") in
    index files "filename_1_uploadDate_1" [ "filename"; "uploadDate" ] ~unique:false;
    index chunks "files_id_1_n_1" [ "files_id"; "n" ] ~unique:true;
    { files; chunks; chunk_size }

  (* what other programs have put there can have a text of any kind as its _id *)
  let id_of text = Option.value ~default:(Bson.String text) (Bson.object_id_of_string text)
  let file id = Bson.Document [ ("_id", id_of id) ]
  let of_file id = ("files_id", id_of id)

  let remove t id =
    ignore (S.remove t.files (file id));
    ignore (S.remove t.chunks (Document [ of_file id ]))

  let chunk id n data : Bson.t =
    Document [ ("_id", Object_id (Query.Id.object_id ())); of_file id; ("n", Int n); ("data", Binary { subtype = 0; data }) ]

  (* Several go together, for each way to a server and each wait for the disk has its price. This much is in memory meanwhile. *)
  let together ~size bytes = max 1 (min 1000 (bytes / size))

  let write t ?filename ?metadata next =
    let id = Query.Id.object_id () in
    let waiting = Buffer.create (min t.chunk_size 65536) and full = together ~size:t.chunk_size 2_000_000 * t.chunk_size in
    (* all that waits, as the chunks from the [n]th on; then which one is next *)
    let send n =
      let length = Buffer.length waiting in
      let many = (length + t.chunk_size - 1) / t.chunk_size in
      let nth i = let at = i * t.chunk_size in chunk id (n + i) (Buffer.sub waiting at (min t.chunk_size (length - at))) in
      ignore (S.insert_many t.chunks (List.init many nth));
      Buffer.clear waiting;
      n + many
    in
    let rec add n part at =
      let free = full - Buffer.length waiting and left = String.length part - at in
      if left < free then (Buffer.add_substring waiting part at left; n)
      else begin
        Buffer.add_substring waiting part at free;
        add (send n) part (at + free)
      end
    in
    let rec go n length = match next () with None -> ignore (send n); length | Some part -> go (add n part 0) (length + String.length part) in
    let some name = Option.fold ~none:[] ~some:(fun v -> [ (name, v) ]) in
    match
      let length = go 0 0 in
      (* last, for with it the file is there *)
      S.insert t.files
        (Document
           ([ ("_id", Bson.Object_id id); ("length", Int64 (Int64.of_int length)); ("chunkSize", Int t.chunk_size);
              ("uploadDate", Date (!Query.Calendar.now ())) ]
           @ some "filename" (Option.map (fun f -> Bson.String f) filename)
           @ some "metadata" metadata))
    with
    | _ -> id
    | exception e ->
      let trace = Printexc.get_raw_backtrace () in
      (try remove t id with _ -> ());
      Printexc.raise_with_backtrace e trace

  let put t ?filename ?metadata bytes =
    let rest = ref (Some bytes) in
    write t ?filename ?metadata (fun () -> let part = !rest in rest := None; part)

  let stat t id = S.find_one t.files (Backend.query ~selector:(file id) ())

  let named t name =
    S.find_one t.files (Backend.query ~selector:(Document [ ("filename", String name) ]) ~sort:(Document [ ("uploadDate", Int (-1)); ("_id", Int (-1)) ]) ())

  let all t = S.find t.files (Backend.query ())
  let number d name = Option.bind (Bson.get d name) Query.Num.whole

  let read t ?(from = 0) ?length id f =
    match stat t id with
    | None -> false
    | Some d ->
      let total = Option.value ~default:0 (number d "length") and size = Option.value ~default:t.chunk_size (number d "chunkSize") in
      if size < 1 then failwith (Printf.sprintf "GridFS: the pieces of the file %s have the size %d" id size);
      let from = max 0 from in
      let until = match length with Some l -> min total (Query.Num.sum from (max 0 l)) | None -> total in
      let some first last : Bson.t = Document [ of_file id; ("n", Document [ ("$gte", Int first); ("$lte", Int last) ]) ] in
      let give at chunk =
        let n = at / size in
        let data = match (Bson.get_int chunk "n", Bson.get chunk "data") with Some i, Some (Binary { data; _ }) when i = n -> data | _ -> "" in
        let first = at - (n * size) and last = min size (until - (n * size)) in
        if String.length data < last then failwith (Printf.sprintf "GridFS: piece %d of the file %s is missing or too short" n id);
        f (if first = 0 && last = String.length data then data else String.sub data first (last - first));
        (n * size) + last
      in
      let rec go at =
        if at < until then begin
          let n = at / size in
          let last = min ((until - 1) / size) (n + together ~size 1_000_000 - 1) in
          let found = S.find t.chunks (Backend.query ~selector:(some n last) ~sort:(Document [ ("n", Int 1) ]) ()) in
          go (List.fold_left give at (if found = [] then [ Bson.Null ] else found))
        end
      in
      go from;
      true

  let get t id =
    let all = Buffer.create 4096 in
    if read t id (Buffer.add_string all) then Some (Buffer.contents all) else None
end
