type t = {
  server : Server.t;
  peer : Peer.t;
  login : Login.t;
  sw : Eio.Switch.t;
  wire : Wire.t;
  mutable listening : unit Eio.Promise.or_exn option;
}

(* ---- in --------------------------------------------------------------------------------------------- *)

let long = 65_536

(* who has not logged in cannot make the server hold much *)
let largest t = if Login.missing t.login then long else t.server.max_message_bytes

(* To read a long one is work like that of a command: others go on meanwhile, and it does not take all the memory there is. *)
let read t message =
  if String.length message <= long then Frame.parse message
  else
    let reading = Running.start ~memory:t.server.tuning.command_memory () in
    Burrow.Turns.taking (fun () -> Running.look reading) (fun () -> Frame.parse message)

let receive t =
  Option.iter (fun listening -> t.listening <- None; Eio.Promise.await_exn listening) t.listening;
  let message = Wire.message t.wire ~largest:(largest t) in
  Counts.received t.server.counts (String.length message);
  read t message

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
      (match Wire.wait t.wire with () -> Eio.Promise.resolve_ok tell () | exception (End_of_file as e) -> gone e);
      `Stop_daemon)

let is_gone t = match Option.bind t.listening Eio.Promise.peek with Some (Error e) -> raise e | Some (Ok ()) | None -> ()

(* ---- out ---------------------------------------------------------------------------------------------- *)

let send t (pieces, length) =
  Counts.sent t.server.counts length;
  Peer.is_sent t.peer (Some length);
  Wire.send t.wire pieces;
  Peer.is_sent t.peer None

(* ---- commands ------------------------------------------------------------------------------------------- *)

let run t running ({ size; documents; _ } : Frame.message) cmd = Dispatch.run t.server t.peer running ~size ~documents cmd

let do_ t running message ~name (cmd : Bson.t) =
  let ok answer = answer @ Answer.values [ ("ok", Float 1.) ] in
  match name with
  | "saslStart" -> ok (Login.begin_ t.login cmd)
  | "saslContinue" -> ok (Login.go_on t.login cmd)
  | "logout" -> Login.out t.login; ok []
  | "hello" | "isMaster" | "ismaster" -> run t running message cmd @ Login.with_hello t.login cmd
  | _ -> run t running message cmd

let do_ t running (message : Frame.message) ~name ~db cmd =
  match t.server.failing with
  | None -> do_ t running message ~name cmd
  | Some failing ->
    let names = match Commands.find name with Some c -> c.name :: c.also | None -> [ name ] in
    Failing.command failing t.peer running ~names ~db ~beside:(List.length message.documents) cmd (fun () -> do_ t running message ~name cmd)

(* A command as it is told to who may not give it: not all of a large one. *)
let shown (cmd : Bson.t) =
  let text = Query.Message.value (Query.Message.for_others cmd) and most = 10_000 in
  if String.length text <= most then text else String.sub text 0 most ^ "..."

(* What a command has written has the time that a change stream tells of it, for programs wait there until they hear of their own write.
   Otherwise it is a time up to which all was there to be read: who watches for changes from then on misses none. *)
let with_times t ~db f =
  if t.server.replica_set = None then f ()
  else begin
    let present = match Burrow.Databases.find t.server.databases db with Some e -> Burrow.Engine.present e | None -> Burrow.Clock.now () in
    let written = ref Burrow.Clock.none in
    let answer = Eio.Fiber.with_binding Burrow.Engine.written written f in
    answer @ Hello.times ~operation:(max present !written)
  end

let tell_of_login t ~name ~db cmd ~seconds =
  if List.mem name Login.commands && Tuning.is_told t.server.tuning ~slow:(Tuning.is_slow t.server.tuning seconds) then
    Peer.tell t.peer
      (let asked = Query.Message.for_others cmd in
       Slow { command = name; db; seconds; asked; origin = None; plan = None; keys = 0; documents = 0; returned = None; error = None })

let answer t message cmd =
  let name = match (cmd : Bson.t) with Document ((name, _) :: _) -> name | _ -> "" in
  let db = Option.value ~default:"" (Fields.text cmd "$db") in
  let server = t.server in
  let takes_long _ = if t.listening = None then listen t in
  let running = Running.start ~takes_long ~memory:server.tuning.command_memory () in
  Server.interrupt server running;
  Peer.does t.peer (Some { running; db; command = cmd; session = None });
  let refuse code why = Answer.refused { code; why; more = [] } in
  let answer =
    with_times t ~db @@ fun () ->
    match Running.work running (fun () -> do_ t running message ~name ~db cmd) with
    | answer -> answer
    | exception Scram.Failed -> refuse 18 "Authentication failed."
    | exception Access.Denied ->
      Peer.tell t.peer (Denied { command = name; db });
      refuse 13 (Printf.sprintf "not authorized on %s to execute command %s" db (shown cmd))
    | exception ((Eio.Cancel.Cancelled _ | Out_of_memory | Failing.Closed) as e) -> raise e
    | exception e -> (
      match Answer.error e with
      | Some e -> Answer.refused e
      | None -> Peer.tell t.peer (Failed { command = name; db; error = e }); refuse 1 (Printexc.to_string e))
  in
  Sweeping.left server.sweeping (Running.grown running);
  let seconds = Running.worked running and command = Commands.find name in
  let known = match command with Some c -> Some c.name | None -> if List.mem name Login.commands then Some name else None in
  let is_a_write = match command with Some { kind = Writes; _ } -> true | _ -> false in
  Metrics.answered server.metrics known answer ~seconds;
  Option.iter (fun top -> Top.note top ~db cmd ~writes:is_a_write ~seconds) server.top;
  tell_of_login t ~name ~db cmd ~seconds;
  answer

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
  match cmd with
  | Document (("getMore", Int64 id) :: _) -> Option.iter (Cursors.kill t.server.cursors) (Cursors.find t.server.cursors ~owner:t.peer.owner id)
  | _ -> ()

let refused code why =
  if code = Frame.no_more then Answer.values [ ("$err", String why); ("code", Int code); ("ok", Float 0.) ] else Answer.refused { code; why; more = [] }

let is_ending t = Eio.Promise.is_resolved t.server.ending

let exchange t (message : Frame.message) cmd =
  let rec go nth cmd =
    let answer = answer t message cmd in
    let next = if message.goes_on then next cmd answer else None in
    Fun.protect ~finally:(fun () -> Answer.give_back answer) (fun () ->
        if not message.no_reply then send t (Frame.reply message ~nth ~more:(next <> None) answer));
    Peer.does t.peer None;
    match next with
    | Some cmd ->
      Eio.Fiber.yield ();
      is_gone t;
      go (nth + 1) cmd
    | None -> ()
  in
  (* a client that does not want the rest ends its connection *)
  try go 0 cmd with e when message.goes_on -> forget_cursor t cmd; raise e

let serve (server : Server.t) flow ~local ~reached ~hear address =
  Eio.Switch.run ~name:"connection" (fun sw ->
      let peer = Peer.make ~local ~reached ~hear ~stop:(Eio.Switch.fail sw) address in
      let t = { server; peer; login = Login.start server peer; sw; wire = Wire.over server.arrivals flow; listening = None } in
      Hashtbl.replace server.peers peer.number peer;
      Peer.tell peer Came;
      Eio.Switch.on_release sw (fun () -> Hashtbl.remove server.peers peer.number; Peer.tell peer Went);
      (* what takes long inside of a document's work, wherever that is, lets others go on in the name of the command *)
      let step () = Option.iter (fun (doing : Peer.doing) -> Running.look doing.running) peer.doing in
      let rec go () =
        let message = receive t in
        (match message.command with
         | Ok cmd -> exchange t message cmd
         | Error (code, why) -> if not message.no_reply then send t (Frame.reply message (refused code why)));
        if not (is_ending t) then go ()
      in
      try Burrow.Turns.taking step go with
      | End_of_file | Failing.Closed -> ()
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e -> Peer.tell peer (Broken e))
