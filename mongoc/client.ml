exception Unreachable of string

let () = Printexc.register_printer (function Unreachable why -> Some ("MongoDB server: " ^ why) | _ -> None)

type time = int * int
type t = { pool : Raw.pool; time : time Atomic.t }
type kind = Raw.kind = Plain | Read | Write | Once
type fields = (string * Bson.t) list

let never = (0, 0)

(* a program that ends does not wait for a server that does not answer *)
let patience = 2.

let connect ~sw address =
  Raw.init ();
  let t = { pool = Eio_unix.run_in_systhread ~label:"mongodb" (fun () -> Raw.open_ address); time = Atomic.make never } in
  Eio.Switch.on_release sw (fun () ->
      Eio.Fiber.first (fun () -> ignore (Inbox.ask (Raw.close t.pool))) (fun () -> Eio_unix.sleep patience));
  t

(* ---- answers ------------------------------------------------------------------------------------- *)

let time t = Atomic.get t.time
let stamp d field = match Bson.get d field with Some (Timestamp { t; i }) -> (t, i) | _ -> never
let timestamp (t, i) : Bson.t = Timestamp { t; i }

let rec heard t now =
  let before = Atomic.get t.time in
  if now > before && not (Atomic.compare_and_set t.time before now) then heard t now

let refused d otherwise = Query.Refused.Refused (Option.value ~default:0 (Bson.get_int d "code"), Option.value ~default:otherwise (Bson.get_string d "errmsg"))

let understood t (o : Raw.outcome) =
  let answer = Codec.decode o.answer in
  heard t (stamp answer "operationTime");
  let error =
    match (o.whose, Bson.get_list answer "writeErrors", Bson.get answer "writeConcernError") with
    | _, Some (e :: _), _ | 0, _, Some e -> Some (refused e o.why)
    | 0, _, None -> None
    | 1, _, _ -> Some (Query.Refused.Refused (o.code, o.why))
    | _ -> Some (Unreachable o.why)
  in
  let again = match Bson.get_list answer "errorLabels" with Some l -> List.mem (Bson.String "TransientTransactionError") l | None -> false in
  match error with None -> answer | Some e -> raise (if again then Burrow_db.Driver.Try_again e else e)

(* ---- commands -------------------------------------------------------------------------------------- *)

type way = { t : t; place : Raw.place; over : bool ref (* the transaction it is part of *) }

let any t = { t; place = Anywhere; over = ref false }

let sent way f = if !(way.over) then raise (Unreachable "the transaction is over") else try f way.place with Failure why -> raise (Unreachable why)
let leave way = match way.place with More cursor -> Raw.forget way.t.pool cursor | Anywhere | Within _ -> ()

(* the answer, and the way to more of it *)
let ask_there way kind ~db (command : fields) =
  let bson = Codec.encode (Document command) in
  let o = sent way (fun place -> Inbox.ask (Raw.command way.t.pool place kind db bson)) in
  let rest = Option.map (fun cursor -> { way with place = More cursor }) o.cursor in
  match understood way.t o with
  | answer -> (answer, rest)
  | exception e -> Option.iter leave rest; raise e

let ask way kind ~db command =
  let answer, rest = ask_there way kind ~db command in
  Option.iter leave rest;
  answer

let run t ~db command = ask (any t) Plain ~db command

(* ---- cursors --------------------------------------------------------------------------------------- *)

let cursor answer name =
  let cursor = Option.value ~default:Bson.Null (Bson.get answer "cursor") in
  let id = match Bson.get cursor "id" with Some (Int64 id) -> id | Some (Int id) -> Int64.of_int id | _ -> 0L in
  let ns = Option.value ~default:"" (Bson.get_string cursor "ns") in
  (* a database has no dot in its name, a collection may *)
  let coll = match String.index_opt ns '.' with Some i -> String.sub ns (i + 1) (String.length ns - i - 1) | None -> ns in
  (id, Option.value ~default:[] (Bson.get_list cursor name), coll)

let batches way kind ~db ~size (command : fields) f =
  let size = [ ("batchSize", Bson.Int size) ] in
  let rec go name (answer, rest) =
    let id, docs, coll = cursor answer name in
    (try f docs with e -> Option.iter leave rest; raise e);
    Option.iter (fun rest -> go "nextBatch" (ask_there rest Plain ~db ([ ("getMore", Bson.Int64 id); ("collection", String coll) ] @ size))) rest
  in
  go "firstBatch" (ask_there way kind ~db (command @ if fst (List.hd command) = "find" then size else [ ("cursor", Document size) ]))

(* as much as fits into an answer, which the server cuts at 16 MB *)
let everything = 1_000_000

let all way kind ~db command =
  let parts = ref [] in
  batches way kind ~db ~size:everything command (fun docs -> parts := docs :: !parts);
  match !parts with [ docs ] -> docs | parts -> List.concat (List.rev parts)

(* ---- transactions ----------------------------------------------------------------------------------- *)

type transaction = { raw : Raw.transaction; way : way }

let begin_ t =
  match Raw.begin_ t.pool with
  | raw -> { raw; way = { t; place = Within raw; over = ref false } }
  | exception Failure why -> raise (Unreachable why)

let within tx = tx.way

let ending tx f = sent tx.way (fun _ -> tx.way.over := true; f tx.raw)
let commit tx = understood tx.way.t (ending tx (fun raw -> Inbox.ask (Raw.commit raw)))
let abort tx = ending tx Raw.abort
