(* Whole commands about texts, compared with what a real mongod answered: see texts.txt in ../conformance. *)
open Support

(* as record.js has it *)
let differs =
  [ "ok"; "id"; "ns"; "nss"; "errmsg"; "$clusterTime"; "operationTime"; "command"; "serverInfo"; "serverParameters"; "explainVersion"; "isCached"; "memLimit";
    "optimizationTimeMillis"; "queryHash"; "queryShapeHash"; "planCacheShapeHash"; "planCacheKey" ]

let rec kept : Bson.t -> Bson.t = function
  | Document fields -> Document (List.filter_map (fun (name, v) -> if List.mem name differs then None else Some (name, kept v)) fields)
  | Array all -> Array (List.map kept all)
  | v -> v

let () = Burrow_text.install ()

let%test_unit "as a real mongod answers" =
  with_server (fun server ->
      let client = server.connect () in
      Option.iter fail (Answers.differences (Answers.ask "texts" (fun cmd -> kept (Client.run client ~db:"texts" (Bson.fields cmd))))))

let () = exit (run ())
