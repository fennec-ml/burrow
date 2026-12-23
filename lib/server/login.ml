type t = { server : Server.t; peer : Peer.t; mutable trying : (string * Account.t option * Scram.t) option }

(* these do not go the way of the others *)
let commands = [ "saslStart"; "saslContinue"; "logout" ]
let start server peer = { server; peer; trying = None }
let missing t = not (Need.is_free t.server) && Need.rights t.server t.peer = None
let nonce () = Base64.encode (Mirage_crypto_rng.generate 24)

let payload name cmd =
  match Bson.get cmd "payload" with
  | None -> Fields.missing name "payload"
  | Some (Binary { data; _ }) -> data
  | Some (String s) -> ( match Base64.decode s with Some data -> data | None -> Query.Refused.refuse 10270 "Failed decoding SASL payload: invalid base64")
  | Some v -> Query.Refused.refuse 2 "Invalid SASLPayload type. Expected Base64 or BinData, got: %s" (Query.Schema.type_name v)

let step ~over payload =
  Answer.values [ ("conversationId", Int 1); ("done", Bool over); ("payload", Binary { subtype = 0; data = payload }) ]

let mechanism cmd =
  let name =
    match Bson.get cmd "mechanism" with
    | Some (String name) -> name
    | None | Some Null -> Fields.missing "saslStart" "mechanism"
    | Some v -> Fields.wrong "saslStart.mechanism" v " 'string'"
  in
  match List.find_opt (fun m -> Scram.name m = name) Scram.mechanisms with
  | Some mechanism -> mechanism
  | None -> Query.Refused.refuse 334 "Received authentication for mechanism %s which is not enabled" name

(* A user that there is not is let go on like the others, and fails like them at the end. *)
let begin_ t cmd =
  let mechanism = mechanism cmd and first = payload "saslStart" cmd in
  let db = match Fields.text cmd "db" with Some db -> db | None -> Option.value ~default:Accounts.home (Fields.text cmd "$db") in
  let user = Scram.user first in
  let account = Accounts.find t.server.accounts ~db user in
  let credential =
    match account with
    | None | Some { credentials = []; _ } -> Scram.nobody ~mechanism ~secret:t.server.secret (Account.shown ~db user)
    | Some a -> (
      match List.find_opt (fun (c : Scram.credential) -> c.mechanism = mechanism) a.credentials with
      | Some credential -> credential
      | None ->
        let name = Scram.name mechanism in
        Query.Refused.refuse 334 "Unable to use %s based authentication for user without any %s credentials registered" name name)
  in
  let state, answer = Scram.challenge credential ~nonce:(nonce ()) first in
  t.trying <- Some (Account.shown ~db user, account, state);
  step ~over:false answer

let go_on t cmd =
  let last = payload "saslContinue" cmd in
  if not (Fields.there cmd "conversationId") then Fields.missing "saslContinue" "conversationId";
  match t.trying with
  | None -> Query.Refused.refuse 17 "No SASL session state found"
  | Some (user, account, state) -> (
    t.trying <- None;
    match (Scram.verify state last, account) with
    | answer, Some account when account.there ->
      Peer.is t.peer (Some account);
      Peer.tell t.peer Logged_in;
      step ~over:true answer
    | _ | (exception Scram.Failed) -> Peer.tell t.peer ~user Login_failed; raise Scram.Failed)

let out t = Peer.is t.peer None

(* ---- with hello ------------------------------------------------------------------------------------------ *)

let split name =
  match String.index_opt name '.' with
  | Some i -> (String.sub name 0 i, String.sub name (i + 1) (String.length name - i - 1))
  | None -> Query.Refused.refuse 2 "UserName must contain a '.' separated database.user pair"

let mechanisms_of t name =
  let db, user = split name in
  let of_account (a : Account.t) = List.map (fun (c : Scram.credential) -> c.mechanism) a.credentials in
  let known = Option.fold ~none:Scram.mechanisms ~some:of_account (Accounts.find t.server.accounts ~db user) in
  Bson.Array (List.map (fun m -> Bson.String (Scram.name m)) known)

(* A driver can begin its login with its first message, which saves one. *)
let with_hello t cmd =
  let offered = match Fields.text cmd "saslSupportedMechs" with Some name -> Answer.values [ ("saslSupportedMechs", mechanisms_of t name) ] | None -> [] in
  match Fields.object_opt cmd "speculativeAuthenticate" with
  | None -> offered
  | Some first -> (
    match begin_ t first with
    | parts -> offered @ [ ("speculativeAuthenticate", Codec.Parts parts) ]
    | exception (Scram.Failed | Query.Refused.Refused _) -> offered)
