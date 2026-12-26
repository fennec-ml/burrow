open Burrow_sift

type fox = { id : string; name : string; at : int64; rank : int; weight : float; dens : string list; mail : string option }

let mail = Sift.(opt "mail" (email string))

let codec =
  Sift.(
    record (fun id name at rank weight dens mail -> { id; name; at; rank; weight; dens; mail })
    |> field doc_id (fun f -> f.id)
    |> field (req "name" (max_len 3 (trim string))) (fun f -> f.name)
    |> field (req "at" date) (fun f -> f.at)
    |> field (dft "rank" (min_i (-2_000_000_000) int) 1) (fun f -> f.rank)
    |> field (req "weight" float) (fun f -> f.weight)
    |> field (opt_list "dens" (pattern "^\\w{2,40}\\d?$" string)) (fun f -> f.dens)
    |> field mail (fun f -> f.mail)
    |> seal)

module Db = Typed.Make (Memory)

let ada = { id = "64b7f0c2a1b2c3d4e5f60718"; name = "Üfé"; at = 1_700_000_000_123L; rank = -1_073_741_824; weight = 0.1; dens = [ "rock7"; "root" ]; mail = None }
let said = function Ok v -> Sift.encode_json codec v | Error errors -> Sift.errors_to_string errors

let () =
  let foxes = Db.open_ (fun _ -> Minimongo.create ()) (Collection.v "foxes" codec ~indexes:Index.[ unique (asc mail) ]) in
  print_endline (Bson.to_string (Sift.to_bson codec ada));
  print_endline (said (Sift.decode codec (Sift.to_bson codec ada)));
  print_endline (said (Sift.decode_json codec {|{"_id": "a", "name": " ab ", "at": 1700000000123, "weight": 3, "rank": -1073741824}|}));
  print_endline (said (Sift.decode_json codec {|{"_id": "a", "name": "1234", "at": 9e30, "weight": 1e400, "rank": 1.5, "dens": ["ok", "?"], "mail": "x"}|}));
  let id = Db.insert foxes { ada with mail = Some "ada@x.io" } in
  let taken = match Db.insert foxes { ada with id = "b"; mail = Some "ada@x.io" } with _ -> "" | exception Sift.Invalid errors -> Sift.errors_to_string errors in
  print_endline (id ^ ": " ^ taken);
  ignore (Db.update foxes ~where:[] (Update.set mail None));
  List.iter (fun f -> print_endline (Sift.encode_json codec f)) (Db.find foxes ~where:[ Filter.eq mail None ] ())
