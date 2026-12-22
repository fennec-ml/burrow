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

  let file id = Bson.Document [ ("_id", Object_id id) ]
  let of_file id = ("files_id", Bson.Object_id id)

  let remove t id =
    ignore (S.remove t.files (file id));
    ignore (S.remove t.chunks (Document [ of_file id ]))

  let write_chunk t id n data =
    ignore
      (S.insert t.chunks
         (Document [ ("_id", Object_id (Query.Id.object_id ())); of_file id; ("n", Int n); ("data", Binary { subtype = 0; data }) ]))

  let write t ?filename ?metadata next =
    let id = Query.Id.object_id () in
    let waiting = Buffer.create (min t.chunk_size 65536) in
    let rec go n length =
      match next () with
      | None ->
        if Buffer.length waiting > 0 then write_chunk t id n (Buffer.contents waiting);
        length
      | Some part ->
        let rec cut n at =
          let free = t.chunk_size - Buffer.length waiting and left = String.length part - at in
          if left < free then (Buffer.add_substring waiting part at left; n)
          else begin
            Buffer.add_substring waiting part at free;
            write_chunk t id n (Buffer.contents waiting);
            Buffer.clear waiting;
            cut (n + 1) (at + free)
          end
        in
        let n = cut n 0 in
        go n (length + String.length part)
    in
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
  let number d name = Option.bind (Bson.get d name) (fun v -> Option.map int_of_float (Bson.as_float v))

  let read t ?(from = 0) ?length id f =
    match stat t id with
    | None -> false
    | Some d ->
      let total = Option.value ~default:0 (number d "length") and size = Option.value ~default:t.chunk_size (number d "chunkSize") in
      let from = max 0 from in
      let until = match length with Some l -> min total (from + max 0 l) | None -> total in
      let rec go at =
        if at < until then begin
          let n = at / size in
          let data =
            match S.find_one t.chunks (Backend.query ~selector:(Document [ of_file id; ("n", Int n) ]) ()) with
            | Some chunk -> ( match Bson.get chunk "data" with Some (Binary { data; _ }) -> data | _ -> "")
            | None -> ""
          in
          let first = at - (n * size) and last = min size (until - (n * size)) in
          if String.length data < last then failwith (Printf.sprintf "GridFS: piece %d of the file %s is missing or too short" n id);
          f (if first = 0 && last = String.length data then data else String.sub data first (last - first));
          go ((n * size) + last)
        end
      in
      go from;
      true

  let get t id =
    let all = Buffer.create 4096 in
    if read t id (Buffer.add_string all) then Some (Buffer.contents all) else None
end
