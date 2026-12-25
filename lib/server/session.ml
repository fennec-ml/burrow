open Query

type last = Unknown | Written | Open of Transaction.t * Bson.t | Committed of string list | Aborted
type t = { key : string; lock : Eio.Mutex.t; mutable number : int64; mutable last : last; mutable used : float }

(* ---- names ---------------------------------------------------------------------------------------- *)

let owner user = Digestif.SHA256.(to_raw_string (digest_string (Option.value ~default:"" user)))

let key ~owner (id : Bson.t) =
  match id with
  | Binary { subtype = 4; data } when String.length data = 16 -> data ^ owner
  | _ -> Refused.refuse 207 "uuid must be a 16-byte binary field with UUID (4) subtype"

let id key : Bson.t = Binary { subtype = 4; data = String.sub key 0 16 }
let owner_of key = String.sub key 16 32

let bson key = Bson.doc [ ("id", id key); ("uid", Binary { subtype = 0; data = owner_of key }) ]
let shown key = Printf.sprintf "%s - %s -  - " (Message.uuid (String.sub key 0 16)) (Base64.encode (owner_of key))

(* ---- all of them ------------------------------------------------------------------------------------- *)

type all = (string, t) Hashtbl.t

let none () : all = Hashtbl.create 64
let most = 100_000

(* as long as drivers count on *)
let lifetime = 1800.
let table (all : all) = all
let find (all : all) key = Hashtbl.find_opt all key

let get (all : all) key =
  match Hashtbl.find_opt all key with
  | Some s -> s.used <- Unix.gettimeofday (); s
  | None ->
    if Hashtbl.length all >= most then
      Refused.refuse 261 "Unable to add session into the cache because the number of active sessions is too high";
    let s = { key; lock = Eio.Mutex.create (); number = -1L; last = Unknown; used = Unix.gettimeofday () } in
    Hashtbl.replace all key s;
    s

let use all key = Option.iter (fun s -> s.used <- Unix.gettimeofday ()) (find all key)
let abort s why = match s.last with Open (t, _) -> Transaction.abort t why; if Transaction.is_over t then s.last <- Aborted | _ -> ()

let end_ (all : all) key =
  Option.iter (fun s -> abort s "the session has ended") (find all key);
  Hashtbl.remove all key

let expire (all : all) ~transactions_after =
  let now = Unix.gettimeofday () in
  let late s = match s.last with Open (t, _) -> now -. Transaction.began t > float_of_int transactions_after | _ -> false in
  let sessions = List.of_seq (Hashtbl.to_seq_values all) in
  List.iter (fun s -> if late s then abort s (Printf.sprintf "the transaction has taken longer than %d seconds" transactions_after)) sessions;
  let ended = List.filter (fun s -> now -. s.used > lifetime) sessions in
  List.iter (fun s -> end_ all s.key) ended

let end_all (all : all) = List.iter (fun key -> end_ all key) (List.of_seq (Hashtbl.to_seq_keys all))

(* ---- what a number says --------------------------------------------------------------------------------- *)

let transaction = Printf.sprintf "Transaction with { txnNumber: %Ld }"

let passed key ~last number =
  Refused.refuse 225 "Retryable write with txnNumber %Ld is prohibited on session %s because a newer retryable write with txnNumber %Ld has already started on this session."
    number (shown key) last

let too_old s number =
  match s.last with
  | Written -> passed s.key ~last:s.number number
  | _ ->
    Refused.refuse 225
      "Cannot start transaction with { txnNumber: %Ld } on session %s because a newer transaction with txnNumberAndRetryCounter { txnNumber: %Ld, txnRetryCounter: 0 } has already started on this session."
      number (shown s.key) s.number

(* whatever was open before has been given up by whoever goes on with another number *)
let move s number last =
  abort s "the session has gone on with another transaction";
  s.number <- number;
  s.last <- last

let begin_transaction s number cmd start =
  if number < s.number then too_old s number;
  if number = s.number then Refused.refuse 117 "Only servers in a sharded cluster can start a new transaction at the active transaction number";
  let t = start () in
  move s number (Open (t, Stable.asked cmd));
  t

let unknown s number =
  Refused.refuse 251
    "Given transaction number %Ld on session %s using txnRetryCounter 0 does not match any in-progress transactions. The active transaction number is %Ld" number
    (shown s.key) s.number

let open_transaction s number cmd =
  if number < s.number then too_old s number;
  if number > s.number then unknown s number;
  match s.last with
  | Open (t, asked) when not (Transaction.is_over t) -> Stable.check_same cmd ~by:"the transaction's first command" asked; t
  | Open _ | Aborted -> Refused.refuse 251 "%s has been aborted." (transaction number)
  | Committed _ -> Refused.refuse 256 "%s has been committed." (transaction number)
  | Unknown | Written -> unknown s number

let begin_write s number =
  if number < s.number then too_old s number;
  match s.last with
  | (Open _ | Committed _ | Aborted) when number = s.number ->
    Refused.refuse 217 "Cannot retry a retryable write that has been converted into a transaction"
  | last ->
    let perhaps = number = s.number || last = Unknown in
    if number > s.number || last = Unknown then move s number Written;
    perhaps

let ended s number last =
  s.number <- number;
  s.last <- last
