open Query

let is_whole = function Bson.Document ((name, _) :: _) -> not (Bson.is_operator_key name) | Document [] -> true | _ -> false

let check : Backend.write -> unit = function
  | Update { change; _ } when is_whole change -> Refused.refuse 9 "Update takes operators like $set or a pipeline; a whole document is for Replace"
  | Replace { document; _ } when not (is_whole document) -> Refused.refuse 9 "Replace takes a whole document; operators like $set are for Update"
  | _ -> ()

let nothing : Backend.written = { inserted = 0; matched = 0; modified = 0; removed = 0; upserted = []; refused = [] }

(* the lists have the last one first *)
let add n (some : Backend.written) (all : Backend.written) : Backend.written =
  let onto l = List.fold_left (fun l (i, x) -> (n + i, x) :: l) l in
  { inserted = all.inserted + some.inserted; matched = all.matched + some.matched; modified = all.modified + some.modified;
    removed = all.removed + some.removed; upserted = onto all.upserted some.upserted; refused = onto all.refused some.refused }

let in_parts ~ordered f writes =
  let rec go n all = function
    | [] -> all
    | writes ->
      let some, many, others = f writes in
      go (n + many) (add n some all) (if ordered && some.refused <> [] then [] else others)
  in
  let all = go 0 nothing writes in
  { all with upserted = List.rev all.upserted; refused = List.rev all.refused }

let one_by_one ~ordered f =
  in_parts ~ordered (function
    | [] -> (nothing, 0, [])
    | write :: others -> ((try f write with Refused.Refused _ as e -> { nothing with refused = [ (0, e) ] }), 1, others))

let settle ~ordered (w : Backend.written) = match w.refused with (_, e) :: _ when ordered -> raise e | _ -> w
