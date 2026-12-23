open Query

let program (ask : Ask.t) what =
  match ask.server.program with
  | Some program -> program
  | None -> Refused.refuse 20 "this server is part of another program, which does not let a client %s" what

let shutdown_fields = Fields.[ ("force", Flag); ("timeoutSecs", Number) ]

(* Who asks for it is not answered: the end of the connection is the answer. *)
let shutdown (ask : Ask.t) =
  (program ask "end it").finish ();
  Peer.does ask.peer None;
  Eio.Fiber.await_cancel ()

let rotate (ask : Ask.t) =
  let failed code = Refused.refuse code "Log rotation failed due to one or more errors" in
  (match Bson.get ask.cmd ask.name with Some (String kind) when kind <> "server" -> failed 4 | _ -> ());
  (try (program ask "rotate its log").rotate_log () with Sys_error _ | Unix.Unix_error _ -> failed 37);
  []

(* What a program that opens an endpoint says to it is not said on a command line, but there it would look like this. *)
let command_line (ask : Ask.t) =
  match ask.server.program with
  | Some program -> List.map (fun (name, v) -> Answer.value name v) (Bson.fields program.arguments)
  | None ->
    let set = if ask.server.failing = None then [] else [ ("setParameter", Bson.doc [ ("enableTestCommands", String "1") ]) ] in
    Answer.values [ ("argv", Array []); ("parsed", Document set) ]

let log_fields = Fields.[ ("getLog", Text) ]
let logs = [ "global"; "startupWarnings" ]

let log (ask : Ask.t) =
  let recent name = Option.value ~default:(0, []) (Option.bind ask.server.program (fun (p : Program.t) -> p.log name)) in
  match Bson.get ask.cmd "getLog" with
  | Some (String "*") -> Answer.values [ ("names", Array (List.map Bson.str logs)) ]
  | Some (String name) when List.mem name logs ->
    let written, lines = recent name in
    Answer.values [ ("totalLinesWritten", Int written); ("log", Array (List.map Bson.str lines)) ]
  | v -> Refused.refuse 96 "No log named '%s'" (match v with Some (String name) -> name | _ -> "")
