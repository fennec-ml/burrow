type t = {
  name : string;
  db : string;
  mutable credentials : Scram.credential list;
  mutable roles : Role.t list;
  mutable inherited : Role.t list;
  mutable privileges : Privilege.t list;
  mutable rights : Privilege.rights;
  mutable there : bool;
}

let make name ~db = { name; db; credentials = []; roles = []; inherited = []; privileges = []; rights = Privilege.rights []; there = true }
let shown ~db name = name ^ "@" ^ db
let bson t = Bson.doc [ ("user", String t.name); ("db", String t.db) ]

let may t roles ~inherited privileges =
  t.roles <- roles;
  t.inherited <- inherited;
  t.privileges <- privileges;
  t.rights <- Privilege.rights privileges

let can_log_in t credentials = t.credentials <- credentials
let is_gone t = t.there <- false

(* ---- as MongoDB keeps them ------------------------------------------------------------------------------ *)

let credentials_bson credentials =
  let one (c : Scram.credential) =
    ( Scram.name c.mechanism,
      Bson.doc
        [ ("iterationCount", Int c.iterations); ("salt", String (Base64.encode c.salt)); ("storedKey", String (Base64.encode c.stored_key));
          ("serverKey", String (Base64.encode c.server_key)) ] )
  in
  Bson.Document (List.map one credentials)

let credentials_of_bson v =
  let one mechanism =
    let ( let* ) = Option.bind in
    let* c = Bson.get v (Scram.name mechanism) in
    let bytes name = Option.bind (Fields.text c name) Base64.decode in
    let* iterations = Fields.number c "iterationCount" in
    let* salt = bytes "salt" in
    let* stored_key = bytes "storedKey" in
    let* server_key = bytes "serverKey" in
    Some { Scram.mechanism; salt; iterations; stored_key; server_key }
  in
  List.filter_map one Scram.mechanisms

let with_password ?(mechanisms = Scram.mechanisms) ?(digested = false) ?pace ~rounds ~user password =
  let one mechanism =
    let password = if mechanism = Scram.Sha1 && not digested then Scram.old_password ~user password else password in
    Scram.credential ~mechanism ?pace ~iterations:(rounds mechanism) ~salt:(Mirage_crypto_rng.generate (Scram.salt_length mechanism)) password
  in
  List.map one mechanisms
