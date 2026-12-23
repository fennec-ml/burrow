let mechanism = "SCRAM-SHA-256"

type t = { server : Server.t; peer : Peer.t; mutable trying : (string * Scram.t) option }

let start server peer = { server; peer; trying = None }
let needed t = t.server.logins <> []
let missing t = needed t && t.peer.user = None
let of_user t user = List.find_opt (fun (l : Server.login) -> l.user = user) t.server.logins
let nonce () = Base64.encode (Mirage_crypto_rng.generate 24)

let payload cmd =
  match Bson.get cmd "payload" with Some (Binary { data; _ }) -> data | Some (String s) -> s | _ -> raise Scram.Failed

let step ~over payload =
  Answer.values [ ("conversationId", Int 1); ("done", Bool over); ("payload", Binary { subtype = 0; data = payload }) ]

let begin_ t cmd =
  if Fields.text cmd "mechanism" <> Some mechanism then Query.Refused.refuse 334 "only %s is supported" mechanism;
  let first = payload cmd in
  let user = Scram.user first in
  let credential = match of_user t user with Some l -> l.credential | None -> Scram.nobody ~secret:t.server.secret user in
  let state, answer = Scram.challenge credential ~nonce:(nonce ()) first in
  t.trying <- Some (user, state);
  step ~over:false answer

let go_on t cmd =
  match t.trying with
  | None -> Query.Refused.refuse 17 "no login has begun"
  | Some (user, state) -> (
    t.trying <- None;
    match (Scram.verify state (payload cmd), of_user t user) with
    | answer, Some l ->
      Peer.is t.peer (Some user) l.roles;
      Peer.tell t.peer Logged_in;
      step ~over:true answer
    | _, None | (exception Scram.Failed) -> Peer.tell t.peer ~user Login_failed; raise Scram.Failed)

let out t = Peer.is t.peer None []

(* A driver can begin its login with its first message, which saves one. *)
let with_hello t cmd =
  let offered = if not (Fields.there cmd "saslSupportedMechs") then [] else Answer.values [ ("saslSupportedMechs", Array [ String mechanism ]) ] in
  match Fields.object_opt cmd "speculativeAuthenticate" with
  | Some first when needed t -> (
    match begin_ t first with
    | parts -> offered @ [ ("speculativeAuthenticate", Codec.Parts parts) ]
    | exception (Scram.Failed | Query.Refused.Refused _) -> offered)
  | _ -> if needed t then offered else []
