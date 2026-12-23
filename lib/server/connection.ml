type endpoint = { server : Server.t; mutable buffers : Cstruct.t list }

type t = {
  endpoint : endpoint;
  peer : Peer.t;
  login : Login.t;
  sw : Eio.Switch.t;
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
  mutable from : Eio.Buf_read.t;
  mutable listening : unit Eio.Promise.or_exn option;
}

let endpoint server = { server; buffers = [] }

(* ---- in --------------------------------------------------------------------------------------------- *)

(* who has not logged in cannot make the server hold much *)
let largest t = if Login.missing t.login then 65_536 else t.endpoint.server.max_message_bytes
let reader (server : Server.t) flow = Eio.Buf_read.of_flow flow ~max_size:(server.max_message_bytes + 1024)

(* the room for a very large message is not kept for the next one *)
let much = 1024 * 1024

let receive t =
  Option.iter (fun listening -> t.listening <- None; Eio.Promise.await_exn listening) t.listening;
  Eio.Buf_read.ensure t.from 4;
  let length = Frame.length (Cstruct.to_string (Eio.Buf_read.peek t.from) ~len:4) in
  if length < 16 || length > largest t then raise (Frame.Malformed (Printf.sprintf "a message of %d bytes" length));
  let message = Eio.Buf_read.take length t.from in
  if length > much && Eio.Buf_read.buffered_bytes t.from = 0 then t.from <- reader t.endpoint.server t.flow;
  Frame.parse message

(* A client sends nothing more until it is answered. So when something comes, or nothing can come any more, while a command
   takes long, that is mostly the end of the client, and then nobody wants the answer. *)
let listen t =
  let heard, tell = Eio.Promise.create () in
  t.listening <- Some heard;
  let gone e =
    Option.iter (fun (doing : Peer.doing) -> Running.end_ doing.running 279 "the client is gone") t.peer.doing;
    Eio.Promise.resolve_error tell e
  in
  Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
      (match Eio.Buf_read.ensure t.from 1 with () -> Eio.Promise.resolve_ok tell () | exception ((End_of_file | Eio.Io _) as e) -> gone e);
      `Stop_daemon)

let is_gone t = match Option.bind t.listening Eio.Promise.peek with Some (Error e) -> raise e | Some (Ok ()) | None -> ()

(* ---- out ---------------------------------------------------------------------------------------------- *)

let at_once = 128 * 1024

(* TLS sends each part as a record, and there are clients that do not take one of the full 16 KB. *)
let record = (16 * 1024) - 256

let rec records buffer = if Cstruct.length buffer <= record then [ buffer ] else let one, rest = Cstruct.split buffer record in one :: records rest

(* Few connections send at the same moment, so they share the buffers. *)
let most_buffers = 16

let send t (bytes, length) =
  let buffer, rest = match t.endpoint.buffers with b :: rest -> (b, rest) | [] -> (Cstruct.create at_once, []) in
  t.endpoint.buffers <- rest;
  let rec go from =
    if from < length then begin
      let n = min at_once (length - from) in
      Cstruct.blit_from_bytes bytes from buffer 0 n;
      Eio.Flow.write t.flow (records (Cstruct.sub buffer 0 n));
      go (from + n)
    end
  in
  Peer.is_sent t.peer (Some length);
  go 0;
  Peer.is_sent t.peer None;
  if List.length t.endpoint.buffers < most_buffers then t.endpoint.buffers <- buffer :: t.endpoint.buffers

(* ---- commands ------------------------------------------------------------------------------------------- *)

let do_ t running ~size ~name (cmd : Bson.t) =
  let ok answer = answer @ Answer.values [ ("ok", Float 1.) ] in
  match name with
  | "saslStart" -> ok (Login.begin_ t.login cmd)
  | "saslContinue" -> ok (Login.go_on t.login cmd)
  | "logout" -> Login.out t.login; ok []
  | "hello" | "isMaster" | "ismaster" -> Dispatch.run t.endpoint.server t.peer running ~size cmd @ Login.with_hello t.login cmd
  | _ -> Dispatch.run t.endpoint.server t.peer running ~size cmd

(* Who reads, and then watches for changes from the time of the answer on, is to miss none. *)
let time name ~before = match Commands.find name with Some { levels = All | All_but_snapshot; _ } -> before | _ -> Burrow.Clock.now ()

let do_ t running ~size ~name ~db cmd =
  match t.endpoint.server.failing with
  | None -> do_ t running ~size ~name cmd
  | Some failing ->
    let names = match Commands.find name with Some c -> c.name :: c.also | None -> [ name ] in
    Failing.command failing t.peer running ~names ~db cmd (fun () -> do_ t running ~size ~name cmd)

(* A command as it is told to who may not give it: without a password, and not all of a large one. *)
let shown (cmd : Bson.t) =
  let hidden (name, v) = (name, if name = "pwd" then Bson.String "xxx" else v) in
  let text = Shown.value (Bson.Document (List.map hidden (Bson.fields cmd))) and most = 10_000 in
  if String.length text <= most then text else String.sub text 0 most ^ "..."

let answer t ~size cmd =
  let name = match (cmd : Bson.t) with Document ((name, _) :: _) -> name | _ -> "" in
  let db = Option.value ~default:"" (Fields.text cmd "$db") in
  let running = Running.start ~takes_long:(fun _ -> if t.listening = None then listen t) () and before = Burrow.Clock.now () in
  Peer.does t.peer (Some { running; db; command = cmd; session = None });
  let refused code why = Answer.refused { code; why; more = [] } in
  let answer =
    match do_ t running ~size ~name ~db cmd with
    | answer -> answer
    | exception Scram.Failed -> refused 18 "Authentication failed."
    | exception Access.Denied ->
      Peer.tell t.peer (Denied { command = name; db });
      refused 13 (Printf.sprintf "not authorized on %s to execute command %s" db (shown cmd))
    | exception ((Eio.Cancel.Cancelled _ | Out_of_memory | Failing.Closed) as e) -> raise e
    | exception e -> (
      match Answer.error e with
      | Some e -> Answer.refused e
      | None -> Peer.tell t.peer (Failed { command = name; db; error = e }); refused 1 (Printexc.to_string e))
  in
  let seconds = Running.worked running in
  (match t.endpoint.server.tuning.slow_ms with
   | Some ms when seconds *. 1000. >= float_of_int ms -> Peer.tell t.peer (Slow { command = name; db; seconds })
   | _ -> ());
  answer @ Hello.times t.endpoint.server (time name ~before)

(* ---- several answers to one message ------------------------------------------------------------------------ *)

(* What the client would ask next: for the rest of a cursor, and for the state of this server after the one that it knows now. *)
let next (cmd : Bson.t) (answer : Answer.t) =
  let part name = List.assoc_opt name answer in
  let at version (name, v) = (name, if name = "topologyVersion" then version else v) in
  match (cmd, part "cursor", part "topologyVersion") with
  | Document (("getMore", _) :: _), Some (Parts cursor), _ when List.assoc_opt "id" cursor <> Some (Value (Int64 0L)) -> Some cmd
  | Document fields, _, Some (Value version) when List.mem_assoc "topologyVersion" fields && part "code" = None ->
    Some (Bson.Document (List.map (at version) fields))
  | _ -> None

let forget_cursor t (cmd : Bson.t) =
  let cursors = t.endpoint.server.cursors in
  match cmd with
  | Document (("getMore", Int64 id) :: _) -> Option.iter (Cursors.kill cursors) (Cursors.find cursors ~owner:t.peer.owner id)
  | _ -> ()

let is_ending t = Eio.Promise.is_resolved t.endpoint.server.ending

let exchange t (message : Frame.message) =
  let rec go nth cmd =
    let answer = answer t ~size:message.size cmd in
    let next = if message.goes_on then next cmd answer else None in
    if not message.no_reply then send t (Frame.reply message ~nth ~more:(next <> None) answer);
    Peer.does t.peer None;
    match next with
    | Some cmd when not (is_ending t) ->
      Eio.Fiber.yield ();
      is_gone t;
      go (nth + 1) cmd
    | _ -> ()
  in
  (* a client that does not want the rest ends its connection *)
  try go 0 message.command with e when message.goes_on -> forget_cursor t message.command; raise e

let serve endpoint flow ~local ~reached ~hear address =
  let server = endpoint.server in
  Eio.Switch.run ~name:"connection" (fun sw ->
      let peer = Peer.make ~local ~reached ~hear ~stop:(Eio.Switch.fail sw) address in
      let flow = (flow :> Eio.Flow.two_way_ty Eio.Resource.t) in
      let t = { endpoint; peer; login = Login.start server peer; sw; flow; from = reader server flow; listening = None } in
      Hashtbl.replace server.peers peer.number peer;
      Peer.tell peer Came;
      Eio.Switch.on_release sw (fun () -> Hashtbl.remove server.peers peer.number; Peer.tell peer Went);
      let rec go () =
        exchange t (receive t);
        if not (is_ending t) then go ()
      in
      try go () with
      | End_of_file | Failing.Closed | Eio.Io (Eio.Net.E (Connection_reset _), _) -> ()
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e -> Peer.tell peer (Broken e))
