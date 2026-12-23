exception Failed

type mechanism = Sha1 | Sha256

let mechanisms = [ Sha1; Sha256 ]
let name = function Sha1 -> "SCRAM-SHA-1" | Sha256 -> "SCRAM-SHA-256"
let digest = function Sha1 -> fun s -> Digestif.SHA1.(to_raw_string (digest_string s)) | Sha256 -> fun s -> Digestif.SHA256.(to_raw_string (digest_string s))

(* HMAC, whose work on the key is done once for all that is signed with it: that is half of it for what is short *)
let signer (module H : Digestif.S) =
  let block = 64 in
  fun key ->
    let key = if String.length key > block then H.(to_raw_string (digest_string key)) else key in
    let padded sign = H.feed_string H.empty (String.init block (fun i -> Char.chr (sign lxor if i < String.length key then Char.code key.[i] else 0))) in
    let inner = padded 0x36 and outer = padded 0x5c in
    fun s -> H.(to_raw_string (get (feed_string outer (to_raw_string (get (feed_string inner s))))))

let hmac = function Sha1 -> signer (module Digestif.SHA1) | Sha256 -> signer (module Digestif.SHA256)

(* in the same time wherever they differ *)
let same a b = String.length a = String.length b && Digestif.SHA256.(equal (digest_string a) (digest_string b))

let xor a b = String.init (String.length a) (fun i -> Char.unsafe_chr (Char.code a.[i] lxor Char.code b.[i]))

(* PBKDF2, of which SCRAM takes the first block alone *)
let salted ?(pace = ignore) ~hmac ~salt ~iterations password =
  let sign = hmac password in
  let first = sign (salt ^ "\000\000\000\001") in
  let sum = Bytes.of_string first in
  let rec go n last =
    if n < iterations then begin
      pace ();
      let next = sign last in
      String.iteri (fun i c -> Bytes.unsafe_set sum i (Char.unsafe_chr (Char.code (Bytes.unsafe_get sum i) lxor Char.code c))) next;
      go (n + 1) next
    end
  in
  go 1 first;
  Bytes.unsafe_to_string sum

type credential = { mechanism : mechanism; salt : string; iterations : int; stored_key : string; server_key : string }

let salt_length = function Sha1 -> 16 | Sha256 -> 28
let usual = function Sha1 -> 10_000 | Sha256 -> 15_000
let client_key hmac salted = hmac salted "Client Key"
let server_key hmac salted = hmac salted "Server Key"

let credential ?(mechanism = Sha256) ?iterations ?pace ~salt password =
  let iterations = Option.value ~default:(usual mechanism) iterations and hmac = hmac mechanism in
  let salted = salted ?pace ~hmac ~salt ~iterations password in
  { mechanism; salt; iterations; stored_key = digest mechanism (client_key hmac salted); server_key = server_key hmac salted }

(* what MongoDB took for a password before it had SHA-256 *)
let old_password ~user password = Digestif.MD5.(to_hex (digest_string (user ^ ":mongo:" ^ password)))

let nobody ?(mechanism = Sha256) ~secret name =
  let made what = hmac Sha256 secret (what ^ name) in
  let salt = String.sub (made "salt") 0 (salt_length mechanism) in
  { mechanism; salt; iterations = usual mechanism; stored_key = made "stored"; server_key = made "server" }

(* ---- messages: a=…,b=… ---------------------------------------------------------------------- *)

let part name message =
  let is s = String.length s >= 2 && s.[0] = name && s.[1] = '=' in
  match List.find_opt is (String.split_on_char ',' message) with
  | Some s -> String.sub s 2 (String.length s - 2)
  | None -> raise Failed

let bytes text = match Base64.decode text with Some s -> s | None -> raise Failed

(* a comma is =2C and an equals sign =3D *)
let escaped name = String.concat "=2C" (String.split_on_char ',' (String.concat "=3D" (String.split_on_char '=' name)))

let unescaped name =
  match String.split_on_char '=' name with
  | [] -> ""
  | first :: rest ->
    let sign s =
      let rest () = String.sub s 2 (String.length s - 2) in
      if String.starts_with ~prefix:"2C" s then "," ^ rest () else if String.starts_with ~prefix:"3D" s then "=" ^ rest () else raise Failed
    in
    String.concat "" (first :: List.map sign rest)

(* without channel binding, which is what "n,," says, and "biws" is that in base64 *)
let no_binding = "n,,"
let bare message = if String.starts_with ~prefix:no_binding message then String.sub message 3 (String.length message - 3) else raise Failed
let signed ~hello ~challenge ~nonce = String.concat "," [ hello; challenge; "c=biws"; "r=" ^ nonce ]

(* ---- the server --------------------------------------------------------------------------------- *)

type t = { credential : credential; nonce : string; hello : string; challenge : string }

let user message = unescaped (part 'n' (bare message))

let challenge credential ~nonce message =
  let hello = bare message in
  let nonce = part 'r' hello ^ nonce in
  let challenge = Printf.sprintf "r=%s,s=%s,i=%d" nonce (Base64.encode credential.salt) credential.iterations in
  ({ credential; nonce; hello; challenge }, challenge)

let verify t message =
  if part 'c' message <> "biws" || part 'r' message <> t.nonce then raise Failed;
  let signed = signed ~hello:t.hello ~challenge:t.challenge ~nonce:t.nonce in
  let { mechanism; stored_key; server_key; _ } = t.credential in
  let hmac = hmac mechanism in
  let signature = hmac stored_key signed and proof = bytes (part 'p' message) in
  if String.length proof <> String.length signature || not (same (digest mechanism (xor proof signature)) stored_key) then raise Failed;
  "v=" ^ Base64.encode (hmac server_key signed)

(* ---- the client ----------------------------------------------------------------------------------- *)

let hello ~user ~nonce = Printf.sprintf "%sn=%s,r=%s" no_binding (escaped user) nonce

let respond ~password ~hello challenge =
  let hello = bare hello and nonce = part 'r' challenge in
  if not (String.starts_with ~prefix:(part 'r' hello) nonce) then raise Failed;
  let iterations = match int_of_string_opt (part 'i' challenge) with Some n when n >= 4096 && n <= 10_000_000 -> n | _ -> raise Failed in
  let hmac = hmac Sha256 in
  let salted = salted ~hmac ~salt:(bytes (part 's' challenge)) ~iterations password in
  let signed = signed ~hello ~challenge ~nonce in
  let key = client_key hmac salted in
  let proof = xor key (hmac (digest Sha256 key) signed) in
  (Printf.sprintf "c=biws,r=%s,p=%s" nonce (Base64.encode proof), "v=" ^ Base64.encode (hmac (server_key hmac salted) signed))
