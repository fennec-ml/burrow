exception Impostor = Scram.Failed

let () = Printexc.register_printer (function Impostor -> Some "the server does not prove that it knows the password as well" | _ -> None)

type t = { send : string -> unit; from : Eio.Buf_read.t; lock : Eio.Mutex.t; mutable last : int }

let ask t ~db command =
  Eio.Mutex.use_rw ~protect:false t.lock (fun () ->
      t.last <- t.last + 1;
      t.send (Frame.request ~id:t.last (Document (command @ [ ("$db", Bson.String db) ])));
      let head = Eio.Buf_read.take 4 t.from in
      let answer = Frame.parse (head ^ Eio.Buf_read.take (Frame.length (Bytes.unsafe_of_string head) 0 - 4) t.from) in
      match answer.command with Ok answer -> answer | Error (_, why) -> raise (Frame.Malformed why))

let run t ~db command =
  let answer = ask t ~db command in
  if Bson.get_float answer "ok" = Some 1. then answer
  else
    Query.Refused.refuse (Option.value ~default:8 (Bson.get_int answer "code")) "%s"
      (Option.value ~default:"the server refused" (Bson.get_string answer "errmsg"))

let payload answer = match Bson.get answer "payload" with Some (Binary { data; _ }) -> data | _ -> raise Scram.Failed

let log_in t (user, password) =
  let hello = Scram.hello ~user ~nonce:(Base64.encode (Mirage_crypto_rng.generate 24)) in
  let data s : Bson.t = Binary { subtype = 0; data = s } in
  let challenge = run t ~db:"admin" [ ("saslStart", Int 1); ("mechanism", String "SCRAM-SHA-256"); ("payload", data hello) ] in
  let id = Option.value ~default:(Bson.Int 1) (Bson.get challenge "conversationId") in
  let answer, expected = Scram.respond ~password ~hello (payload challenge) in
  let last = run t ~db:"admin" [ ("saslContinue", Int 1); ("conversationId", id); ("payload", data answer) ] in
  if payload last <> expected then raise Scram.Failed

let connect ~sw ~net ?tls ?login address =
  if tls <> None || login <> None then Mirage_crypto_rng_unix.use_default ();
  let flow = Eio.Net.connect ~sw net address in
  let over flow =
    { send = (fun s -> Eio.Flow.copy_string s flow); from = Eio.Buf_read.of_flow flow ~max_size:(64 * 1024 * 1024); lock = Eio.Mutex.create (); last = 0 }
  in
  let t = match tls with Some config -> over (Tls_eio.client_of_flow config flow) | None -> over flow in
  Option.iter (log_in t) login;
  t
