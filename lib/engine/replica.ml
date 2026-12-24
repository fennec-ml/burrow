type t = Engine.t

let create engine =
  if Engine.log engine = None then
    if Engine.collection_names engine = [] then Engine.keep_log engine (Some Oplog.usual)
    else invalid_arg "Replica.create: this database has no log, which would say how far it is a copy";
  Engine.oplog_follow engine;
  engine

let last_applied t = (Engine.oplog_last t).lsn

exception Too_stale

let () = Printexc.register_printer (function Too_stale -> Some "the source has dropped entries of its log that are missing here: only a new backup helps" | _ -> None)

let step t ~pull =
  match pull ~after:(last_applied t) with
  | None -> raise Too_stale
  | Some entries ->
    Engine.oplog_apply t entries;
    List.length entries
