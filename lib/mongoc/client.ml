exception Unreachable of { why : string; maybe_done : bool }

let () =
  Printexc.register_printer (function
    | Unreachable { why; maybe_done } -> Some ("MongoDB server: " ^ why ^ if maybe_done then ", and it is not known whether this was done" else "")
    | _ -> None)

exception Try_again of exn

let misfit info = Option.fold ~none:"" ~some:(fun why -> ": " ^ Bson.brief why) (Bson.get info "details")

let away ?(maybe_done = false) why = Unreachable { why = Advice.unreachable why; maybe_done }
let unreachable why = raise (away why)

type time = int
type t = { pool : Raw.pool; ask : (Raw.inbox -> int -> Raw.job) -> Raw.outcome; time : time Atomic.t }
type kind = Raw.kind = Plain | Read | Primary | Write | Once | News
type fields = (string * Bson.t) list

let never = 0

(* a program that ends does not wait for a server that does not answer *)
let patience = 2.

(* For [waitQueueTimeoutMS]. *)
let in_time limit job wait =
  Eio.Fiber.first wait (fun () ->
      Eio_unix.sleep limit;
      if Raw.take_back job then unreachable "all connections were busy for too long";
      Eio.Fiber.await_cancel ())

let connect ~sw address =
  Result.iter_error invalid_arg (Url.parse address);
  Raw.init ();
  let pool = try Eio_unix.run_in_systhread ~label:"mongodb" (fun () -> Raw.open_ address) with Failure why -> unreachable why in
  let ask = match Raw.queue_time pool with 0 -> Inbox.ask ?around:None | ms -> Inbox.ask ~around:(in_time (float ms /. 1000.)) in
  let t = { pool; ask; time = Atomic.make never } in
  Eio.Switch.on_release sw (fun () ->
      Eio.Fiber.first (fun () -> ignore (Inbox.ask (Raw.close t.pool))) (fun () -> Eio_unix.sleep patience));
  t

(* ---- answers ------------------------------------------------------------------------------------- *)

let time t = Atomic.get t.time

(* seconds, and which one it was in that second *)
let bits = 30
let moment t i = (t lsl bits) lor min i ((1 lsl bits) - 1)
let stamp d field = match Bson.get d field with Some (Timestamp { t; i }) -> moment t i | _ -> never
let timestamp time : Bson.t = Timestamp { t = time lsr bits; i = time land ((1 lsl bits) - 1) }

(* a token begins with its time *)
let time_of_token token =
  match Option.bind token (fun token -> Bson.get_string token "_data") with
  | Some data when String.length data >= 18 && String.starts_with ~prefix:"82" data -> (
    let number from = int_of_string_opt ("0x" ^ String.sub data from 8) in
    match (number 2, number 10) with Some seconds, Some i -> moment seconds i | _ -> never)
  | _ -> never

(* A read of the state at some time says when it was answered, but knows of nothing later than that state. And a new change stream begins
   with the time of its first token, which can be later than it says: not all that was written before has reached a majority. *)
let told answer =
  let cursor = Option.value ~default:Bson.Null (Bson.get answer "cursor") in
  let state = stamp cursor "atClusterTime" in
  if state <> never then state else max (stamp answer "operationTime") (time_of_token (Bson.get cursor "postBatchResumeToken") - 1)

let rec heard t now =
  let before = Atomic.get t.time in
  if now > before && not (Atomic.compare_and_set t.time before now) then heard t now

let number d name = Option.value ~default:0 (Bson.get_int d name)
let list d name = Option.value ~default:[] (Bson.get_list d name)
let refusal d =
  let why = Option.value ~default:"the server does not say why" (Bson.get_string d "errmsg") in
  match (number d "code", Bson.get d "errInfo") with
  | (121 as code), Some info ->
    let id = Option.fold ~none:"" ~some:(fun id -> ": " ^ Bson.to_string id) (Bson.get info "failingDocumentId") in
    Query.Refused.Refused (code, why ^ id ^ misfit info)
  | code, _ -> Query.Refused.Refused (code, why)

(* What it says of single writes is part of the answer. A transaction can be done again as long as its end is not in doubt, also if
   it was a new connection that broke at once, of which libmongoc says no more than that. *)
let understood ~within ({ answer; _ } as o : Raw.outcome) =
  let error =
    match (o.whose, Bson.get answer "writeConcernError") with
    | 0, None -> None
    | 0, Some e -> Some (refusal e)
    | 1, _ when list answer "writeErrors" <> [] -> None
    | 1, _ when o.code = Query.Refused.failed_validation -> Some (refusal answer)
    | 1, _ -> Some (Query.Refused.Refused (o.code, Advice.refused o.code o.why))
    | whose, _ -> Some (away ~maybe_done:(whose = 3) o.why)
  in
  let says label = List.mem (Bson.String label) (list answer "errorLabels") in
  let again = says "TransientTransactionError" || (within && o.whose <> 3 && says "RetryableError") in
  match error with None -> answer | Some e -> raise (if again then Try_again e else e)

(* ---- commands -------------------------------------------------------------------------------------- *)

type way = { t : t; place : Raw.place; within : bool; over : bool ref (* the transaction it is part of *) }

let any t = { t; place = Anywhere; within = false; over = ref false }

let sent way f = if !(way.over) then unreachable "the transaction is over" else try f way.place with Failure why -> unreachable why
let leave way = match way.place with More cursor -> Raw.forget way.t.pool cursor | Anywhere | Within _ -> ()

let send way kind ~db bson =
  let o = sent way (fun place -> way.t.ask (Raw.command way.t.pool place kind db bson)) in
  if kind <> Primary then heard way.t (told o.answer);
  let rest = Option.map (fun cursor -> { way with place = More cursor }) o.cursor in
  match understood ~within:way.within o with
  | answer -> (answer, rest)
  | exception e -> Option.iter leave rest; raise e

let ask_there way kind ~db (command : fields) = send way kind ~db (Codec.encode (Document command))

let ask way kind ~db command =
  let answer, rest = ask_there way kind ~db command in
  Option.iter leave rest;
  answer

let run t ~db command =
  let answer = ask (any t) Plain ~db command in
  match list answer "writeErrors" with [] -> answer | e :: _ -> raise (refusal e)

(* ---- cursors --------------------------------------------------------------------------------------- *)

let cursor answer name =
  let cursor = Option.value ~default:Bson.Null (Bson.get answer "cursor") in
  let id = match Bson.get cursor "id" with Some (Int64 id) -> id | Some (Int id) -> Int64.of_int id | _ -> 0L in
  let ns = Option.value ~default:"" (Bson.get_string cursor "ns") in
  (* a database has no dot in its name, a collection may *)
  let coll = match String.index_opt ns '.' with Some i -> String.sub ns (i + 1) (String.length ns - i - 1) | None -> ns in
  (id, list cursor name, coll)

(* as much as fits into an answer, which the server cuts at 16 MB *)
let everything = 1_000_000

let read ?(size = everything) ~db first f =
  let rec go name (answer, rest) =
    let id, docs, coll = cursor answer name in
    (try f docs with e -> Option.iter leave rest; raise e);
    let more rest = ask_there rest Plain ~db [ ("getMore", Bson.Int64 id); ("collection", String coll); ("batchSize", Int size) ] in
    Option.iter (fun rest -> go "nextBatch" (more rest)) rest
  in
  go "firstBatch" first

let batches way kind ~db ~size (command : fields) f =
  let first = [ ("batchSize", Bson.Int size) ] in
  read ~size ~db (ask_there way kind ~db (command @ if fst (List.hd command) = "find" then first else [ ("cursor", Document first) ])) f

let all way kind ~db command =
  let parts = ref [] in
  batches way kind ~db ~size:everything command (fun docs -> parts := docs :: !parts);
  match !parts with [ docs ] -> docs | parts -> List.concat (List.rev parts)

(* ---- transactions ----------------------------------------------------------------------------------- *)

type transaction = { raw : Raw.transaction; way : way }

let begin_ t =
  match Raw.begin_ t.pool with
  | raw -> { raw; way = { t; place = Within raw; within = true; over = ref false } }
  | exception Failure why -> unreachable why

let within tx = tx.way

let ending tx f = sent tx.way (fun _ -> tx.way.over := true; f tx.raw)
let abort tx = ending tx Raw.abort

let commit tx =
  let o = ending tx (fun raw -> Inbox.ask (Raw.commit raw)) in
  heard tx.way.t (told o.answer);
  understood ~within:true o
