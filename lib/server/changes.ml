open Burrow
open Query

type t = {
  engine : Engine.t;
  db : string;
  only : string option;
  stages : Aggregate.t;
  mutable after : int64;
  mutable over : bool; mutable closed : bool; (* the collection is gone *)
}

let lsn_of token =
  match Option.bind (Bson.get_string token "_data") Int64.of_string_opt with
  | Some n -> n
  | None -> Refused.refuse 50811 "a resume token that is not from here: %s" (Bson.to_string token)

let token lsn = Bson.doc [ ("_data", Bson.str (Int64.to_string lsn)) ]

(* the last entry before a moment, found by halving *)
let before engine ~seconds =
  let rec go low high =
    (* [low] is before it, and [high] is not or is the end *)
    if Int64.compare (Int64.sub high low) 1L <= 0 then low
    else
      let middle = Int64.add low (Int64.div (Int64.sub high low) 2L) in
      match Engine.oplog_tail engine ~from_lsn:(Int64.pred middle) ~limit:1 with
      | { ts; lsn; _ } :: _ when ts < seconds -> go (max lsn middle) high
      | _ -> go low middle
  in
  go (Int64.pred (Engine.oplog_floor engine)) (Int64.succ (Engine.oplog_lsn engine))

let known = [ "resumeAfter"; "startAfter"; "startAtOperationTime"; "fullDocument" ]

let open_ engine ~db ~only spec stages =
  List.iter (fun (k, _) -> if not (List.mem k known) then Refused.refuse 72 "Burrow does not have '%s' for $changeStream" k) (Bson.fields spec);
  let after =
    match (Fields.object_opt spec "resumeAfter", Fields.object_opt spec "startAfter", Bson.get spec "startAtOperationTime") with
    | Some token, _, _ | None, Some token, _ -> lsn_of token
    | None, None, Some (Timestamp { t; _ }) -> before engine ~seconds:(float_of_int t)
    | None, None, Some v -> Fields.wrong "$changeStream.startAtOperationTime" v " 'timestamp'"
    | None, None, None -> Engine.oplog_lsn engine
  in
  if Int64.compare (Int64.succ after) (Engine.oplog_floor engine) < 0 then
    Refused.refuse 286 "the log does not go back to where the change stream is to go on";
  { engine; db; only; stages = Aggregate.compile stages; after; over = false; closed = false }

let resume_token t = token t.after

let event t (e : Oplog.entry) =
  let place name = Bson.doc [ ("db", Bson.str t.db); ("coll", Bson.str name) ] in
  let event kind fields =
    let ms = Int64.of_float (e.ts *. 1000.) in
    Bson.Document
      ([ ("_id", token e.lsn); ("operationType", Bson.str kind); ("clusterTime", Bson.Timestamp { t = int_of_float e.ts; i = 1 });
         ("wallTime", Bson.Date ms) ]
      @ fields)
  in
  let ns = ("ns", place e.ns) and key = ("documentKey", Bson.doc [ ("_id", e.id) ]) in
  let document = Option.value ~default:Bson.Null e.doc in
  let ended events = if t.only = None then events else (t.over <- true; events @ [ event "invalidate" [] ]) in
  match e.op with
  | Insert -> [ event "insert" [ ns; key; ("fullDocument", document) ] ]
  | Delete -> [ event "delete" [ ns; key ] ]
  | Update ->
    (* the log has the document as it became, not what was changed *)
    let fields = Diff.fields_without_id document in
    let description = Bson.doc [ ("updatedFields", fields); ("removedFields", Array []); ("truncatedArrays", Array []) ] in
    [ event "update" [ ns; key; ("updateDescription", description); ("fullDocument", document) ] ]
  | Command -> (
    match e.doc with
    | Some (Document [ ("drop", _) ]) -> ended [ event "drop" [ ns ] ]
    | Some (Document [ ("rename", String into) ]) -> ended [ event "rename" [ ns; ("to", place into) ] ]
    | _ -> [])

let concerns t (e : Oplog.entry) = match t.only with None -> true | Some name -> e.ns = name

(* What was written up to now. A client that asks again and again is made to wait, as in MongoDB, until there is something. *)
let rec next t ~docs ~wait =
  if t.closed then Query.Refused.refuse 237 "the cursor was killed";
  let entries = Engine.oplog_tail t.engine ~from_lsn:t.after ~limit:(max 1 docs) in
  let rec take = function
    | [] -> []
    | (e : Oplog.entry) :: rest ->
      t.after <- e.lsn;
      let events = if concerns t e then event t e else [] in
      if t.over then events else events @ take rest
  in
  match List.of_seq (Aggregate.run t.stages (List.to_seq (take entries))) with
  | [] when t.over -> []
  | [] when entries <> [] -> next t ~docs ~wait
  | [] when wait > 0. ->
    let pause = Float.min wait 0.02 in
    Eio_unix.sleep pause;
    next t ~docs ~wait:(wait -. pause)
  | events -> events

let at_end t = t.over
let close t = t.closed <- true
