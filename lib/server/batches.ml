open Burrow
open Query

(* a reply holds 16 MB and a little more *)
let most_bytes = 16 * 1024 * 1024

let reply ~id ~ns ~first ?(more = []) ?(as_of = []) batch : Answer.t =
  let batch = ((if first then "firstBatch" else "nextBatch"), batch) in
  [ ("cursor", Parts ((batch :: more) @ Answer.values ([ ("id", Bson.Int64 id); ("ns", String ns) ] @ as_of))) ]

let filled fill =
  let all = Gathered.create () in
  match fill all with
  | left -> (Gathered.array all, left)
  | exception e -> Gathered.drop all; raise e

(* as many as fit, but one at least: how many there are then, and what is left *)
let rec put all n ~docs = function
  | doc :: rest when n < docs && Gathered.put_text all doc ~bytes:most_bytes -> put all (n + 1) ~docs rest
  | left -> (n, left)

let encode docs = List.map Limits.encode_made docs
let at_a_time = 100

(* What the stages make of some documents, until there are enough or no more. A document can become many, each with all that it has beside what they were made
   of. So the next one goes through once there is nothing left of the one before it, and what is not sent yet stays as values, which share the rest. A mistake
   behind a full batch is for who asks for the next one. *)
let through ask (p : Cursors.piped) ~docs =
  let some n = Engine.next ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ~bytes:most_bytes p.from (min at_a_time (docs - n)) in
  let n = ref 0 and over = ref [] in
  let is_full () = !n >= docs || not (List.is_empty !over) in
  let fill all =
    let fits doc = Gathered.put_text all (Limits.encode_made doc) ~bytes:most_bytes && (incr n; true) in
    let rec from_before = function doc :: rest when not (is_full ()) && fits doc -> from_before rest | rest -> rest in
    let push doc = if is_full () || not (fits doc) then over := doc :: !over; true in
    let rec coming () =
      match p.coming with
      | _ when is_full () -> Seq.Nil
      | doc :: rest -> p.coming <- rest; Seq.Cons (doc, coming)
      | [] when Engine.at_end p.from -> Seq.Nil
      | [] -> p.coming <- some !n; coming ()
    in
    p.over <- from_before p.over;
    if List.is_empty p.over && not (is_full ()) then begin
      Option.iter raise p.wrong;
      (try ignore (Aggregate.run ~into:{ push; finish = ignore } p.through coming) with Refused.Refused _ as e when is_full () -> p.wrong <- Some e);
      p.over <- List.rev !over
    end
  in
  let some, () = filled fill in
  (some, List.is_empty p.over && Option.is_none p.wrong && List.is_empty p.coming && Engine.at_end p.from)

(* What comes next, and whether that was the last of it. If there are as many as were asked for MongoDB does not look for more behind
   them: so the cursor goes on, and the batch after it can be empty. *)
let next ask (source : Cursors.source) ~docs ~wait : Codec.part * bool * _ =
  let is_last (some : Codec.apart) at_end = at_end && some.documents < docs in
  let of_these rest = filled (fun all -> snd (put all 0 ~docs rest)) in
  match source with
  | Found _ | Piped _ | Tail _ | Ready _ | Listed _ when docs = 0 -> (Raws [], false, [])
  | Found f ->
    let some = Engine.next_gathered ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) f.from ~docs ~bytes:most_bytes in
    f.most <- f.most - some.documents;
    let at_end = Engine.at_end f.from in
    (Apart some, f.most <= 0 || (f.by_id && at_end) || is_last some at_end, [])
  | Tail t ->
    let look () = match t.next ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ~docs with [] when not (t.at_end ()) -> None | some -> Some some in
    let some = match (look (), t.again) with None, Some again when wait > 0. -> Running.waiting ask.running (fun () -> again ~seconds:wait look) | some, _ -> some in
    (Raws (Option.value ~default:[] some), t.at_end (), [])
  | Piped p ->
    let some, is_over = through ask p ~docs in
    (Apart some, is_last some is_over, [])
  | Ready r ->
    let some, rest = of_these r.rest in
    r.rest <- rest;
    (Apart some, is_last some (rest = []), [])
  | Listed l ->
    let some, rest = of_these l.rest in
    l.rest <- rest;
    (Apart some, rest = [], [])
  | Changes c ->
    let look () = match Changes.next c ~pace:(Ask.pace ask) ~docs () with [] when not (Changes.at_end c) -> None | some -> Some some in
    let some = match look () with None when wait > 0. -> Running.waiting ask.running (fun () -> Changes.await c ~seconds:wait look) | some -> some in
    let over = Changes.at_end c in
    let more = ("postBatchResumeToken", Changes.token c) :: if over then [ ("invalidated", Bson.Bool true) ] else [] in
    (Raws (Option.value ~default:[] some), over, Answer.values more)

(* ---- the first ---------------------------------------------------------------------------------------- *)

let usual = 101

(* the time that a client gives is for all its batches, but not for one that waits *)
let left (ask : Ask.t) (source : Cursors.source) =
  match source with Tail { again = Some _; _ } -> infinity | _ -> Running.deadline ask.running -. Unix.gettimeofday ()

let keep (ask : Ask.t) ~ns ~no_timeout source =
  Option.iter (fun key -> ignore (Session.get ask.server.sessions key)) ask.session;
  let transaction = Option.bind ask.transaction (fun _ -> Fields.long ask.cmd "txnNumber") in
  let functions = ask.functions in
  let rest () = Ask.end_functions functions in
  Cursors.add ask.server.cursors ~ns ~owner:ask.peer.owner ?session:ask.session ?transaction ?snapshot:ask.snapshot ~asked:ask.cmd ~no_timeout ~rest
    ~left:(left ask source) source

(* the collection of a cursor is gone, or there is no index for what was asked, or a stage reads from what it cannot *)
let before_it = [ 27; 167; 175; 291; 51174; 51175; 51183; 10787901 ]

let during ?(understood = ignore) what f =
  let told why = Printf.sprintf "Executor error during %s :: caused by :: %s" what why in
  try f () with
  | Refused.Refused (code, why) when not (List.mem code before_it) -> understood (); Refused.refuse code "%s" (told why)
  | Answer.Failed e when not (List.mem e.code before_it) -> raise (Answer.Failed { e with why = told e.why })

let command name ns = name ^ (if name = "find" then " command: " else " command on namespace: ") ^ ns

(* what goes wrong in the stages of a pipeline, also of one that a [mapReduce] or the [find] of a view was made of *)
let pipeline (ask : Ask.t) ns = command (match ask.name with "mapReduce" | "mapreduce" -> "MapReduce" | _ -> "aggregate") ns

let first (ask : Ask.t) ~ns ?(by = ask.name) ?(only = false) ?(no_timeout = false) ~docs source =
  let or_close f ~also = try f () with e -> also (); Cursors.close source; raise e in
  let some, ended, more = or_close (fun () -> during (command by ns) (fun () -> next ask source ~docs ~wait:0.)) ~also:ignore in
  let answer id = reply ~id ~ns ~first:true ~more ~as_of:(Ask.as_of ask) some in
  if ended || only then begin Cursors.close source; answer 0L end
  else answer (or_close (fun () -> keep ask ~ns ~no_timeout source) ~also:(fun () -> Answer.give_back (answer 0L)))

let of_cursor_option (ask : Ask.t) = Option.value ~default:usual (Fields.number (Fields.object_ ask.cmd "cursor") "batchSize")
let listed ask ~ns docs = first ask ~ns ~docs:(of_cursor_option ask) (Listed { rest = encode docs })
let made ask ~ns docs = first ask ~ns ~docs:(of_cursor_option ask) (Ready { rest = encode docs })
let none ns = reply ~id:0L ~ns ~first:true (Raws [])

(* ---- those after it ------------------------------------------------------------------------------------- *)

let more = Fields.[ ("getMore", Long); ("collection", Text); ("batchSize", Count); ("term", Long); ("lastKnownCommittedOpTime", Any); ("includeQueryStatsMetrics", Flag) ]

(* what is still to come is waited for so long, if the client does not say *)
let patience = 1.

let same_place (ask : Ask.t) name (c : Cursors.cursor) =
  let ns = Ask.namespace ask name in
  if ns <> c.ns then
    Refused.refuse 13 "Requested getMore on namespace '%s', but cursor belongs to a different namespace %s" ns c.ns;
  let shown = function Some key -> Session.shown key | None -> "none" in
  match (c.session, ask.session) with
  | None, Some key -> Refused.refuse 50736 "Cannot run getMore on cursor %Ld, which was not created in a session, in session %s" c.id (shown (Some key))
  | Some key, None -> Refused.refuse 50737 "Cannot run getMore on cursor %Ld, which was created in session %s, without an lsid" c.id (shown (Some key))
  | Some a, Some b when a <> b -> Refused.refuse 50738 "Cannot run getMore on cursor %Ld, which was created in session %s, in session %s" c.id (shown (Some a)) (shown (Some b))
  | _ -> (
    match (c.transaction, ask.transaction) with
    | None, Some _ -> Refused.refuse 50740 "Cannot run getMore on cursor %Ld, which was not created in a transaction, in a transaction" c.id
    | Some n, None -> Refused.refuse 50741 "Cannot run getMore on cursor %Ld, which was created in transaction %Ld, without a txnNumber" c.id n
    | _ -> ())

(* What was read and not sent would be missing in the next batch, so there is none after an error. *)
let or_end (ask : Ask.t) (c : Cursors.cursor) f =
  match Ask.within ask c.snapshot f with
  | answer -> answer
  | exception e -> (
    Cursors.remove ask.server.cursors c;
    match (Answer.error e, c.source) with
    | Some e, Changes _ -> raise (Answer.Failed (Answer.labelled (Labels.of_stream e.code) e))
    | _ -> raise e)

let get_more (ask : Ask.t) =
  let id = Option.get (Fields.long ask.cmd "getMore") and asked = Options.time ask.cmd in
  let name = Ask.collection_name ask (Bson.get ask.cmd "collection") in
  let docs = match Fields.number ask.cmd "batchSize" with None | Some 0 -> max_int | Some n -> n in
  Cursors.using ask.server.cursors ~owner:ask.peer.owner ~running:ask.running id (fun c ->
      same_place ask name c;
      Stable.check_same ask.cmd ~by:"the cursor-creating command" (Stable.asked c.asked);
      Seen.goes_on ask.seen c.asked;
      Running.limit ask.running c.left;
      let waits = match c.source with Changes _ | Tail { again = Some _; _ } -> true | Found _ | Piped _ | Tail _ | Ready _ | Listed _ -> false in
      let wait =
        match asked with
        | Some _ when not waits -> Refused.refuse 2 "cannot set maxTimeMS on getMore command for a non-awaitData cursor"
        | Some seconds -> seconds
        | None -> if waits then patience else 0.
      in
      let docs = match c.source with Changes _ -> min docs 1000 | _ -> docs in
      or_end ask c (fun ask ->
          Option.iter (Failing.more ~limited:(c.left < infinity)) ask.server.failing;
          let some, ended, more = during "getMore" (fun () -> next ask c.source ~docs ~wait) in
          Cursors.spend c (Running.worked ask.running);
          if ended then Cursors.remove ask.server.cursors c;
          reply ~id:(if ended then 0L else id) ~ns:c.ns ~first:false ~more ~as_of:(Ask.as_of ask) some))

let kill = Fields.[ ("cursors", List) ]

let kill_cursors (ask : Ask.t) =
  ignore (Ask.collection ask);
  let ids = List.map (function Bson.Int64 id -> id | v -> Fields.wrong "killCursors.cursors.0" v " 'long'") (Fields.list ask.cmd "cursors") in
  let known id = Cursors.find ask.server.cursors ~owner:ask.peer.owner id in
  let killed, unknown = List.partition (fun id -> known id <> None) ids in
  List.iter (fun id -> Option.iter (Cursors.kill ask.server.cursors) (known id)) killed;
  let ids l = Bson.Array (List.map (fun id -> Bson.Int64 id) l) in
  Answer.values [ ("cursorsKilled", ids killed); ("cursorsNotFound", ids unknown); ("cursorsAlive", ids []); ("cursorsUnknown", ids []) ]
