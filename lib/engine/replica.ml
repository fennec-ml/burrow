type t = Engine.t

let create engine = engine
let last_applied = Engine.oplog_lsn

let step t ~pull =
  let entries = pull ~from_lsn:(last_applied t) in
  if entries <> [] then Engine.oplog_apply t entries;
  List.length entries

let lag t ~source_lsn = Int64.sub source_lsn (last_applied t)
let too_stale t ~source_floor = Int64.compare (Int64.succ (last_applied t)) source_floor < 0
