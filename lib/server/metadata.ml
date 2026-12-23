open Query

let most = 1024
let longest_name = 128
let missing what = Refused.refuse 183 "Missing required %s in the client metadata document" what

let part doc ~needed name texts =
  match Bson.get doc name with
  | None -> if needed then missing (Printf.sprintf "sub-document '%s'" name)
  | Some (Document _ as d) ->
    let text field =
      match Bson.get d field with
      | Some (String _) -> ()
      | None -> if needed then missing (Printf.sprintf "field '%s.%s'" name field)
      | Some _ -> Refused.refuse 14 "The '%s.%s' field must be a string in the client metadata document" name field
    in
    List.iter text texts
  | Some _ -> Refused.refuse 14 "The '%s' field is required to be a BSON document in the client metadata document" name

let check = function
  | Some (Bson.Document _ as doc) ->
    if String.length (Codec.encode doc) > most then
      Refused.refuse 185 "The client metadata document must be less then or equal to %d bytes" most;
    part doc ~needed:false "application" [ "name" ];
    (match Fields.text (Fields.object_ doc "application") "name" with
     | Some name when String.length name > longest_name ->
       Refused.refuse 184 "The 'application.name' field must be less then or equal to %d bytes in the client metadata document" longest_name
     | _ -> ());
    part doc ~needed:true "driver" [ "name"; "version" ];
    part doc ~needed:true "os" [ "type" ]
  | _ -> Refused.refuse 14 "The client metadata document must be a document"
