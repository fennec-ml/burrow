exception Unreachable of string

let () = Printexc.register_printer (function Unreachable why -> Some ("MongoDB server: " ^ why) | _ -> None)

type t = { pool : Raw.pool; closed : bool Atomic.t; running : int Atomic.t; time : int Atomic.t }
type kind = Raw.kind = Plain | Read | Write
type fields = (string * Bson.t) list

(* libmongoc blocks. This cannot be cancelled once it runs *)
let aside f = Eio_unix.run_in_systhread ~label:"libmongoc" f

let enter t =
  Atomic.incr t.running;
  if Atomic.get t.closed then begin
    Atomic.decr t.running;
    raise (Unreachable "the connection is closed")
  end

let leave t = Atomic.decr t.running

(* the pool must not go while a command, perhaps of another domain, is on its way *)
let using t f = enter t; Fun.protect ~finally:(fun () -> leave t) f

let connect ~sw address =
  Raw.init ();
  let t = { pool = Raw.open_ address; closed = Atomic.make false; running = Atomic.make 0; time = Atomic.make 0 } in
  Eio.Switch.on_release sw (fun () ->
      Atomic.set t.closed true;
      aside (fun () ->
          while Atomic.get t.running > 0 do Unix.sleepf 0.001 done;
          Raw.close t.pool));
  t

(* ---- answers ------------------------------------------------------------------------------------- *)

let time t = Atomic.get t.time
(* an int has 63 bits: 32 for the seconds, and there are never 2^30 changes in one *)
let stamp = function Bson.Timestamp { t; i } -> (t lsl 30) lor i | _ -> 0

let rec heard t now =
  let before = Atomic.get t.time in
  if now > before && not (Atomic.compare_and_set t.time before now) then heard t now

let understood t (o : Raw.outcome) =
  let answer = Codec.decode o.answer in
  Option.iter (fun at -> heard t (stamp at)) (Bson.get answer "operationTime");
  let error =
    match (o.whose, Bson.get_list answer "writeErrors") with
    | _, Some (e :: _) ->
      let code = Option.value ~default:o.code (Bson.get_int e "code") and why = Option.value ~default:o.why (Bson.get_string e "errmsg") in
      Some (Query.Refused.Refused (code, why))
    | 0, _ -> None
    | 1, _ -> Some (Query.Refused.Refused (o.code, o.why))
    | _ -> Some (Unreachable o.why)
  in
  let again = match Bson.get_list answer "errorLabels" with Some l -> List.mem (Bson.String "TransientTransactionError") l | None -> false in
  match error with None -> answer | Some e -> raise (if again then Burrow_db.Driver.Try_again e else e)

(* ---- commands -------------------------------------------------------------------------------------- *)

type way = Any of t | Line of t * Raw.line

let any t = Any t
let encoded (command : fields) = Codec.encode (Document command)

(* what blocks has [blocking] in its name, or belongs to Raw *)
let blocking_ask way kind ~db command =
  let bson = encoded command in
  match way with
  | Any t -> understood t (Raw.command t.pool kind db bson)
  | Line (t, line) -> understood t (Raw.line_command line kind db bson)

let blocking_line t = try Raw.line t.pool with Failure why -> raise (Unreachable why)
let client = function Any t | Line (t, _) -> t
let ask way kind ~db command = using (client way) (fun () -> aside (fun () -> blocking_ask way kind ~db command))

let on_connection t f =
  using t (fun () ->
      let line = aside (fun () -> blocking_line t) in
      Fun.protect
        ~finally:(fun () -> Eio.Cancel.protect (fun () -> aside (fun () -> Raw.hang_up t.pool line)))
        (fun () -> f (Line (t, line))))

let cursor answer name =
  let cursor = Option.value ~default:Bson.Null (Bson.get answer "cursor") in
  let id = match Bson.get cursor "id" with Some (Int64 id) -> id | Some (Int id) -> Int64.of_int id | _ -> 0L in
  let ns = Option.value ~default:"" (Bson.get_string cursor "ns") in
  (* a database has no dot in its name, a collection may *)
  let coll = match String.index_opt ns '.' with Some i -> String.sub ns (i + 1) (String.length ns - i - 1) | None -> ns in
  (id, Option.value ~default:[] (Bson.get_list cursor name), coll)

(* The answer to an open cursor's command, then those to all [getMore]s. *)
let read ask ~size (command : fields) f =
  let size = [ ("batchSize", Bson.Int size) ] in
  let id, docs, coll = cursor (ask (command @ if List.hd command |> fst = "find" then size else [ ("cursor", Bson.Document size) ])) "firstBatch" in
  f docs;
  let coll = Bson.String coll in
  let rec more id =
    if id <> 0L then begin
      let id, docs, _ = cursor (ask ([ ("getMore", Bson.Int64 id); ("collection", coll) ] @ size)) "nextBatch" in
      f docs;
      more id
    end
  in
  try more id with e -> (try ignore (ask [ ("killCursors", coll); ("cursors", Array [ Int64 id ]) ]) with _ -> ()); raise e

(* as much as fits into an answer, which the server cuts at 16 MB *)
let everything = 1_000_000

let all way kind ~db command =
  let blocking way =
    let batches = ref [] in
    read (blocking_ask way kind ~db) ~size:everything command (fun docs -> batches := docs :: !batches);
    match !batches with [ docs ] -> docs | batches -> List.concat (List.rev batches)
  in
  let t = client way in
  using t (fun () ->
      aside (fun () ->
          match way with
          | Line _ -> blocking way
          | Any t ->
            let line = blocking_line t in
            Fun.protect ~finally:(fun () -> Raw.hang_up t.pool line) (fun () -> blocking (Line (t, line)))))

let batches way kind ~db ~size command f =
  let on way = read (ask way kind ~db) ~size command f in
  match way with Line _ -> on way | Any t -> on_connection t on

let run t ~db command = ask (Any t) Plain ~db command

(* ---- transactions ----------------------------------------------------------------------------------- *)

type transaction = { t : t; line : Raw.line }

let hang_up tx = Fun.protect ~finally:(fun () -> leave tx.t) (fun () -> Raw.hang_up tx.t.pool tx.line)

let begin_ t =
  enter t;
  match aside (fun () -> blocking_line t) with
  | exception e -> leave t; raise e
  | line -> (
    let tx = { t; line } in
    match Raw.begin_ line with () -> tx | exception Failure why -> aside (fun () -> hang_up tx); raise (Unreachable why))

let within tx = Line (tx.t, tx.line)
let ending tx f = Eio.Cancel.protect (fun () -> aside (fun () -> Fun.protect ~finally:(fun () -> hang_up tx) f))
let commit tx = ending tx (fun () -> ignore (understood tx.t (Raw.commit tx.line)))
let abort tx = ending tx (fun () -> Raw.abort tx.line)
