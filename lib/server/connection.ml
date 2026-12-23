type t = {
  server : Server.t;
  peer : Peer.t;
  login : Login.t;
  sw : Eio.Switch.t;
  wire : Wire.t;
  mutable listening : unit Eio.Promise.or_exn option;
}

(* ---- in --------------------------------------------------------------------------------------------- *)

(* who has not logged in cannot make the server hold much *)
let largest t = if Login.missing t.login then 65_536 else t.server.max_message_bytes

let receive t =
  Option.iter (fun listening -> t.listening <- None; Eio.Promise.await_exn listening) t.listening;
  Frame.parse (Wire.message t.wire ~largest:(largest t))

(* A client sends nothing more until it is answered. So when something comes, or nothing can come any more, while a command
   takes long, that is mostly the end of the client, and then nobody wants the answer. *)
let listen t running =
  let heard, tell = Eio.Promise.create () in
  t.listening <- Some heard;
  Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
      (match Wire.wait t.wire with
       | () -> Eio.Promise.resolve_ok tell ()
       | exception (End_of_file as e) -> Running.end_ running 279 "the client is gone"; Eio.Promise.resolve_error tell e);
      `Stop_daemon)

(* ---- out ---------------------------------------------------------------------------------------------- *)

let send t (bytes, length) =
  Peer.is_sent t.peer (Some length);
  Wire.send t.wire bytes ~length;
  Peer.is_sent t.peer None

(* ---- commands ------------------------------------------------------------------------------------------- *)

let do_ t running ~size ~name (cmd : Bson.t) =
  let ok answer = answer @ Answer.values [ ("ok", Float 1.) ] in
  match name with
  | "saslStart" -> ok (Login.begin_ t.login cmd)
  | "saslContinue" -> ok (Login.go_on t.login cmd)
  | "logout" -> Login.out t.login; ok []
  | "hello" | "isMaster" | "ismaster" -> Dispatch.run t.server t.peer running ~size cmd @ Login.with_hello t.login cmd
  | _ -> Dispatch.run t.server t.peer running ~size cmd

(* Who reads, and then watches for changes from the time of the answer on, is to miss none. *)
let time name ~before = match Commands.find name with Some { reads = true; _ } -> before | _ -> Burrow.Clock.now ()

let do_ t running ~size ~name ~db cmd =
  match t.server.failing with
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
  let running = Running.start ~takes_long:(listen t) () and before = Burrow.Clock.now () in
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
  let seconds = Unix.gettimeofday () -. Running.since running in
  (match t.server.tuning.slow_ms with
   (* one that waits for changes is meant to *)
   | Some ms when name <> "getMore" && seconds *. 1000. >= float_of_int ms -> Peer.tell t.peer (Slow { command = name; db; seconds })
   | _ -> ());
  answer @ Hello.times t.server (time name ~before)

let serve (server : Server.t) flow ~local ~reached ~hear address =
  Eio.Switch.run ~name:"connection" (fun sw ->
      let peer = Peer.make ~local ~reached ~hear ~stop:(Eio.Switch.fail sw) address in
      let t = { server; peer; login = Login.start server peer; sw; wire = Wire.over flow; listening = None } in
      Hashtbl.replace server.peers peer.number peer;
      Peer.tell peer Came;
      Eio.Switch.on_release sw (fun () -> Hashtbl.remove server.peers peer.number; Peer.tell peer Went);
      let rec go () =
        let message = receive t in
        let answer =
          match message.command with
          | Ok command -> answer t ~size:message.size command
          | Error (code, why) -> Answer.refused { code; why; more = [] }
        in
        if not message.no_reply then send t (Frame.reply message answer);
        Peer.does t.peer None;
        if not (Eio.Promise.is_resolved server.ending) then go ()
      in
      try go () with
      | End_of_file | Failing.Closed -> ()
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e -> Peer.tell peer (Broken e))
