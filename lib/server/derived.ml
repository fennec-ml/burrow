open Burrow
open Query

(* ---- the views ----------------------------------------------------------------------------------------- *)

let views_of e = List.filter Engine.is_view (List.map (Engine.collection e) (Engine.collection_names e))
let views (ask : Ask.t) = Option.fold ~none:[] ~some:views_of (Ask.engine_opt ask)
let view ask c = Bson.Document (("_id", Bson.str (Ask.namespace ask (Engine.name c))) :: Bson.fields (Engine.options c))

(* ---- the log ---------------------------------------------------------------------------------------------- *)

let log = "oplog.rs"
let reach (ask : Ask.t) = Option.value ~default:Oplog.usual (Databases.logs ask.server.databases)

(* In a program that has a replica set for its clients there may have been no need for it so far. *)
let open_log (ask : Ask.t) ~since ~backwards =
  let databases = ask.server.databases in
  if Databases.logs databases = None then Databases.keep_logs databases ();
  Oplog_reader.open_ databases ~since ~backwards

(* as they come, up to the last by now or for ever *)
let read_log (ask : Ask.t) ~vars ~backwards ~skip ~limit ~fields selector : Cursors.source =
  let reader = open_log ask ~since:(Oplog_reader.since selector) ~backwards in
  let stages = Aggregate.compile ~vars (Aggregate.of_find ~fields selector) in
  let tail = Fields.flag ask.cmd "tailable" and skip = ref skip and left = ref limit and over = ref false in
  let next ~pace ~effort:_ ~docs =
    let rec go docs room all =
      if docs = 0 || room <= 0 || !left = 0 then List.rev all
      else
        match Oplog_reader.next ~pace reader with
        | None -> over := true; List.rev all
        | Some entry -> (
          match Aggregate.run stages (Seq.return entry) with
          | [ _ ] when !skip > 0 -> decr skip; go docs room all
          | [ shown ] -> decr left; let shown = Limits.encode_made shown in go (docs - 1) (room - String.length shown) (shown :: all)
          | _ -> go docs room all)
    in
    go docs Batches.most_bytes []
  in
  let again = if Fields.flag ask.cmd "awaitData" then Some (Oplog_reader.await reader) else None in
  Tail { next; at_end = (fun () -> (not tail) && (!over || !left = 0)); again }

(* ---- all of them --------------------------------------------------------------------------------------------- *)

let names ask = (if views ask = [] then [] else [ "system.views" ]) @ if Ask.is_log ask log then [ log ] else []

let described (ask : Ask.t) name =
  let more = [ ("info", Bson.doc [ ("readOnly", Bson.Bool ask.server.read_only) ]) ] in
  if name = log then ("options", Bson.doc [ ("capped", Bool true); ("size", Int (reach ask).bytes); ("autoIndexId", Bool false) ]) :: more
  else (("options", Bson.doc []) :: more) @ [ ("idIndex", Document (Key.description Key.id)) ]

let sizes (ask : Ask.t) name =
  let weigh (sizes : Engine.sizes) doc = { sizes with documents = sizes.documents + 1; weight = sizes.weight + Codec.length doc } in
  match name with
  | "system.views" when views ask <> [] ->
    Some (Kind.ordinary, List.fold_left weigh { documents = 0; weight = 0; exact = true; bytes = 0; index_bytes = [] } (List.map (view ask) (views ask)))
  | _ when Ask.is_log ask name -> Some (Kind.capped (reach ask).bytes, Oplog_reader.size ask.server.databases)
  | _ -> None

let documents ask name stages =
  match name with
  | "system.views" -> List.to_seq (List.map (view ask) (views ask))
  | _ when Ask.is_log ask name ->
    let since = match stages with Bson.Document [ ("$match", selector) ] :: _ -> Oplog_reader.since selector | _ -> Clock.none in
    let reader = open_log ask ~since ~backwards:false in
    Seq.of_dispenser (fun () -> Oplog_reader.next ~pace:(Ask.pace ask) reader)
  | _ -> Seq.empty

(* What there is not is not asked: so [$near], which no stage can have, is nothing but a selector that finds nothing. *)
let is_there ask name = name = "system.views" || Ask.is_log ask name
let run ask ~vars name stages = if is_there ask name then Aggregate.run ~pace:(Ask.pace ask) (Aggregate.compile ~vars stages) (documents ask name stages) else []
let all ask ~vars name stages = run ask ~vars name stages

let find ask ~vars name ~sort ?(skip = 0) ?(limit = 0) ~fields selector : Cursors.source =
  if Ask.is_log ask name && (sort = Bson.Document [] || Hint.is_natural sort) then
    let backwards = Bson.get_int sort "$natural" = Some (-1) in
    read_log ask ~vars ~backwards ~skip ~limit:(if limit = 0 then max_int else limit) ~fields selector
  else Ready { rest = List.map Limits.encode_made (run ask ~vars name (Aggregate.of_find ~sort ~skip ~limit ~fields selector)) }

let drop ask name =
  if Ask.is_log ask name then Refused.refuse 5255000 "can't drop live oplog while replicating";
  match (name, Ask.engine_opt ask) with
  | "system.views", Some e -> List.iter (fun c -> Engine.drop_collection e (Engine.name c)) (views_of e)
  | _ -> ()
