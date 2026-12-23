(* What anybody can send: commands with parts of others in them, and messages with bytes that are changed, left out or put in twice, and with
   lengths that are not true. Each is answered or ends its connection. None finds a mistake of ours or keeps others from going on, and who has not
   logged in reads and writes nothing. BURROW_SEED=<n> BURROW_ROUNDS=1 does one round again, and more rounds try more. *)

open Support

let pick l = List.nth l (Random.int (List.length l))
let one_in n = Random.int n = 0

(* ---- commands ----------------------------------------------------------------------------------------- *)

let login =
  let sasl name payload = [ (name, i 1); ("conversationId", i 1); ("mechanism", s "SCRAM-SHA-256"); ("payload", Bson.Binary { subtype = 0; data = payload }) ] in
  [ sasl "saslStart" "n,,n=ann,r=0123456789abcdef"; sasl "saslContinue" ("c=biws,r=0123456789abcdef,p=" ^ String.make 43 'A' ^ "="); [ ("logout", i 1) ] ]

let commands =
  let on (db, commands) = List.map (fun command -> d (command @ [ ("$db", s db) ])) commands in
  Array.of_list (List.concat_map on [ ("t", Samples.reading); ("t", Samples.writing); ("admin", Samples.on_admin); ("t", Samples.others); ("admin", login) ])

let command () = commands.(Random.int (Array.length commands))
let rec parts (v : Bson.t) = v :: (match v with Document d -> List.concat_map (fun (_, v) -> parts v) d | Array l -> List.concat_map parts l | _ -> [])

(* at one place there is something else, which can be a part of any command *)
let rec other (v : Bson.t) : Bson.t =
  let one l f = let at = Random.int (List.length l) in List.mapi (fun i x -> if i = at then f x else x) l in
  let field (name, v) = if one_in 9 then (fst (pick (Bson.fields (command ()))), v) else (name, other v) in
  match v with
  | Document (_ :: _ as fields) when not (one_in 5) -> Document (one fields field)
  | Array (_ :: _ as l) when not (one_in 5) -> Array (one l other)
  | _ -> if one_in 2 then pick Samples.strange else pick (parts (command ()))

(* ---- messages ------------------------------------------------------------------------------------------- *)

let message op body = int32 (16 + String.length body) ^ int32 1 ^ int32 0 ^ int32 op ^ body

(* documents stand in the command or beside it *)
let sections fields =
  match List.partition (fun (name, _) -> List.mem name [ "documents"; "updates"; "deletes"; "ops" ]) fields with
  | [ (name, Bson.Array docs) ], rest when one_in 2 ->
    let docs = List.filter_map (function Bson.Document _ as doc -> Some (Codec.encode doc) | _ -> None) docs in
    let data = String.concat "" (name :: "\000" :: docs) in
    "\000" ^ Codec.encode (d rest) ^ "\001" ^ int32 (4 + String.length data) ^ data
  | _ -> "\000" ^ Codec.encode (d fields)

let sent command =
  let body = int32 (pick [ 0; 0; 0; 0; 0; 1; 2; 0x10000 ]) ^ sections (Bson.fields command) in
  match Random.int 12 with
  | 0 -> message 2004 (int32 0 ^ "t.$cmd\000" ^ int32 0 ^ int32 (-1) ^ Codec.encode command)
  | 1 -> message 2012 (int32 2013 ^ int32 (String.length body) ^ String.make 1 (Char.chr (Random.int 5)) ^ body)
  | _ -> message 2013 body

let rec changed whole =
  let size = String.length whole and part whole from until = String.sub whole from (until - from) in
  let at = Random.int (size - 3) in
  let behind = at + Random.int (min 40 (size - at)) in
  let put set = let bytes = Bytes.of_string whole in set bytes at; Bytes.to_string bytes in
  let now =
    match Random.int 6 with
    | 0 -> put (fun b at -> Bytes.set_uint8 b at (Random.int 256))
    | 1 -> put (fun b at -> Bytes.set_uint8 b at (Bytes.get_uint8 b at lxor (1 lsl Random.int 8)))
    | 2 -> put (fun b at -> Bytes.set_int32_le b at (Int32.of_int (pick [ -1; 0; 1; 4; 5; 15; 16; size - 1; size; size + 1; 100_000; 0x7fffffff ])))
    | 3 -> part whole 0 at ^ part whole behind size
    | 4 -> part whole 0 behind ^ part whole at size
    | _ -> let other = sent (command ()) in part whole 0 at ^ part other (Random.int (String.length other)) (String.length other)
  in
  if String.length now < 20 then changed whole else if one_in 3 then changed now else now

(* its length is true nearly always, or nothing behind that is ever looked at *)
let says_its_length whole = if one_in 20 then whole else int32 (String.length whole) ^ String.sub whole 4 (String.length whole - 4)

let rec others v = if one_in 2 then other v else others (other v)

let rec anything () =
  match if one_in 3 then says_its_length (changed (sent (command ()))) else sent (others (command ())) with
  | whole -> whole
  (* a value that no document can have *)
  | exception (Query.Refused.Refused _ | Codec.Malformed _ | Invalid_argument _) -> anything ()

(* ---- a server that is asked ---------------------------------------------------------------------------------- *)

(* Whoever has sent all says so, and reads what comes until the server ends it. *)
let answers server messages =
  let flow = server.flow () in
  let from = Eio.Buf_read.of_flow flow ~max_size:100_000_000 in
  let write () = try List.iter (fun m -> Eio.Flow.copy_string m flow) messages; Eio.Flow.shutdown flow `Send with Eio.Io _ -> () in
  let rec read all =
    match Support.message { write = ignore; from; close = ignore } with answer -> read (answer :: all) | exception (End_of_file | Eio.Io _) -> all
  in
  Fun.protect (fun () -> snd (Eio.Fiber.pair write (fun () -> read []))) ~finally:(fun () -> Eio.Flow.close flow)

(* An OP_REPLY says something of twenty bytes before its document, and an OP_MSG has the kind of its section there. *)
let document answer =
  let from = if String.get_int32_le answer 12 = 1l then 36 else 21 in
  Codec.decode (String.sub answer from (String.length answer - from))

let a_mistake (e : Event.t) =
  match e.what with Failed { error; _ } -> Some error | Broken (Frame.Malformed _) -> None | Broken error -> Some error | _ -> None

let secret = "what nobody else is to see"
let has_secret = Query.Pattern.(matches (compile secret))

let round server ~other ~logged_in seed =
  Random.init seed;
  let messages = List.init (1 + Random.int 3) (fun _ -> anything ()) in
  let wrong what = fail (Printf.sprintf "BURROW_SEED=%d BURROW_ROUNDS=1, or some rounds before that one: %s\n%s" seed what (String.concat "\n" (List.map String.escaped messages))) in
  server.events := [];
  let answers = answers server messages in
  List.iter (fun e -> wrong (Printexc.to_string e)) (List.filter_map a_mistake !(server.events));
  if (not logged_in) && List.exists has_secret answers then wrong "it was told";
  match (List.map document answers, Client.ask other ~db:"t" [ ("ping", i 1) ]) with
  | _ -> ()
  | exception e -> wrong (Printexc.to_string e)

let number name usual = Option.fold ~none:usual ~some:int_of_string (Sys.getenv_opt name)

(* so many rounds, or as many as there is time for *)
let ask ?users ~seconds () =
  let first = number "BURROW_SEED" 1 and rounds = number "BURROW_ROUNDS" 0 and logged_in = users = None in
  with_server ?users ~max_command_memory:200_000_000 (fun server ->
      let collection db = let e = Burrow.Databases.get server.databases db in (e, Burrow.Engine.collection e "c") in
      let has_secrets n (e, c) = check_eq "what is kept" ~show:string_of_int ~expected:n ~got:(Burrow.Engine.count e c (d [ ("t", s secret) ])) in
      let known = collection "t" and unknown = collection "unknown" in
      let fill (e, c) = ignore (Burrow.Engine.insert_many e c (List.init 5 (fun n -> d [ ("_id", i n); ("a", i n); ("b", i (n / 2)); ("l", l [ i n ]); ("t", s secret) ]))) in
      List.iter fill [ known; unknown ];
      let other = server.connect () and until = Unix.gettimeofday () +. seconds in
      let rec go n = if if rounds > 0 then n < rounds else Unix.gettimeofday () < until then begin round server ~other ~logged_in (first + n); go (n + 1) end in
      go 0;
      has_secrets 5 unknown;
      if not logged_in then has_secrets 5 known)

let%test_unit "who may do everything" = ask ~seconds:0.8 ()
let%test_unit "who has not logged in" = ask ~users:[ Burrow_server.user "ann" ~password:"secret" ] ~seconds:0.8 ()
let () = exit (run ())
