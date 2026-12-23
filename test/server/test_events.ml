(* What change streams tell, compared with what a real mongod told: see events.txt in ../conformance. *)
open Support

let list name q = match Bson.get q name with Some (Array l) -> l | _ -> []
let fields name q = match Bson.get q name with Some (Document d) -> d | _ -> []

(* without what is another one each time, as record.js has it *)
let plainly () =
  let seen = ref [] in
  let number uuid =
    if not (List.mem uuid !seen) then seen := !seen @ [ uuid ];
    let before = List.length (List.take_while (( <> ) uuid) !seen) in
    s (Printf.sprintf "uuid %d" (before + 1))
  in
  let name_of coll =
    match String.split_on_char '.' coll with
    | "tmp" :: "agg_out" :: _ -> "tmp.agg_out"
    | first :: rest when String.starts_with ~prefix:"tmp" first && String.length first = 8 -> String.concat "." ("tmp" :: rest)
    | _ -> coll
  in
  let rec plain key (v : Bson.t) : Bson.t =
    match (key, v) with
    | "_id", Document (("_data", _) :: _) -> s "token"
    | ("clusterTime" | "wallTime" | "lsid" | "txnNumber"), _ -> s key
    | "coll", String coll -> s (name_of coll)
    | _, Binary { subtype = 4; data } -> number data
    | _, Array all -> Array (List.map (plain "") all)
    | _, Document all -> Document (List.map (fun (key, v) -> (key, plain key v)) all)
    | _ -> v
  in
  plain ""

(* in the database that it names *)
let send run cmd =
  let db = match List.assoc_opt "$db" cmd with Some (Bson.String db) -> db | _ -> "events" in
  run ~db (List.remove_assoc "$db" cmd)

let transactions = ref 0

let together run cmds =
  incr transactions;
  let own first = [ ("lsid", d [ ("id", Bson.Binary { subtype = 4; data = String.make 16 's' }) ]); ("txnNumber", Int64 (Int64.of_int !transactions)); ("autocommit", no) ] @ first in
  List.iteri (fun n cmd -> ignore (send run (Bson.fields cmd @ own (if n = 0 then [ ("startTransaction", yes) ] else [])))) cmds;
  ignore (send run (("$db", s "admin") :: ("commitTransaction", i 1) :: own []))

let do_ run cmd = match list "transaction" cmd with [] -> ignore (send run (Bson.fields cmd)) | cmds -> together run cmds

(* all that a new stream tells of what is done now, and has been done after what it begins with *)
let stream run q ~on spec work =
  let db = List.filter (fun (name, _) -> name = "$db") (Bson.fields q) in
  let opened = send run (db @ [ ("aggregate", on); ("pipeline", l (d [ ("$changeStream", d spec) ] :: list "stages" q)); ("cursor", d []) ]) in
  work ();
  let collection = match on with Bson.String _ -> on | _ -> s "$cmd.aggregate" in
  let rec rest answer ~first =
    let events = batch answer in
    if Bson.equal (cursor answer) (i 0) then (events, [ ("end", yes) ])
    else if events = [] && not first then (events, [])
    else
      match send run (db @ [ ("getMore", cursor answer); ("collection", collection); ("maxTimeMS", i 1) ]) with
      | next -> let more, how = rest next ~first:false in (events @ more, how)
      | exception Query.Refused.Refused (code, _) -> (events, [ ("error", i code) ])
  in
  rest opened ~first:true

let told run q =
  List.iter (fun name -> ignore (run ~db:name [ ("dropDatabase", i 1) ])) [ "events"; "events2" ];
  List.iter (do_ run) (list "before" q);
  let on = Option.get (Bson.get q "on") and refused = ref [] in
  let work () = List.iter (fun cmd -> try do_ run cmd with Query.Refused.Refused (code, _) -> refused := i code :: !refused) (list "do" q) in
  let events, how = stream run q ~on (fields "stream" q) work in
  let known (name, v) =
    let of_event field = (name, get field (List.nth events (match v with Bson.Int n -> n | _ -> 0))) in
    match name with "resumeAfter" | "startAfter" -> of_event "_id" | "startAtOperationTime" -> of_event "clusterTime" | _ -> (name, v)
  in
  let plain = plainly () in
  let shown (events, how) = List.map (fun (name, v) -> (name, plain v)) (("events", l events) :: how) in
  let again spec =
    let on = Option.value ~default:on (Bson.get spec "on") and spec = List.remove_assoc "on" (Bson.fields spec) in
    match stream run q ~on (List.map known spec) ignore with
    | answer -> d (shown answer)
    | exception Query.Refused.Refused (code, _) -> d [ ("error", i code) ]
  in
  let first = shown (events, how) in
  let or_none name = function [] -> [] | some -> [ (name, l some) ] in
  d (first @ or_none "refused" (List.rev !refused) @ or_none "again" (List.map again (list "again" q)))

let%test_unit "as a real mongod tells it" =
  with_server ~log:Burrow.Oplog.usual (fun server ->
      let client = server.connect () in
      Option.iter fail (Answers.differences (Answers.ask "events" (told (fun ~db cmd -> Client.run client ~db cmd)))))

let () = exit (run ())
