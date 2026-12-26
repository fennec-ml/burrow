(* The binding to libmongoc. Nothing here waits: a job is done by the thread of a connection, and its ticket comes into the inbox
   that was given with it. Then [answer] has what there is to know, once. All raise [Failure] once the pool is closed. *)

type pool
type inbox
type transaction
type cursor
type job

type place =
  | Anywhere
  | More of cursor  (** which comes back with the answer, if there is still more *)
  | Within of transaction

type kind =
  | Plain  (** to the primary, as it is *)
  | Read  (** to where the address says that reads go, and again if the connection broke *)
  | Primary  (** the same, but to the primary: for what a collection is, and not what is in it *)
  | Write  (** with the write concern of the address *)
  | Once  (** the same, and again if the connection broke: the server does it once, however often it comes *)
  | News  (** to open a change stream and to read from it: like a read, through a connection of its own, one more than [maxPoolSize] *)

(* 0 for no error, 1 for the server's, 2 for one on the way there, and 3 if it was sent and the server may have done it *)
type outcome = { whose : int; code : int; why : string; answer : Bson.t; cursor : cursor option }

external init : unit -> unit = "burrow_mongoc_init"
external open_ : string -> pool = "burrow_mongoc_open"
external close : pool -> inbox -> int -> job = "burrow_mongoc_close"

external command : pool -> place -> kind -> string -> string -> inbox -> int -> job
  = "burrow_mongoc_command_bytecode" "burrow_mongoc_command"

external forget : pool -> cursor -> unit = "burrow_mongoc_forget" [@@noalloc]
(* that nobody reads to its end *)

external begin_ : pool -> transaction = "burrow_mongoc_begin"
external commit : transaction -> inbox -> int -> job = "burrow_mongoc_commit"
external abort : transaction -> unit = "burrow_mongoc_abort" [@@noalloc]

external queue_time : pool -> int = "burrow_mongoc_queue_time" [@@noalloc]
(* how many ms a job may wait for a connection, 0 for as long as it takes *)

external take_back : job -> bool = "burrow_mongoc_take_back" [@@noalloc]
(* it has none yet, and will not be done *)

(* the same, with where the bytes of the answer are and how many *)
type reply = { whose : int; code : int; why : string; at : int; size : int; cursor : cursor option }

external reply : job -> reply = "burrow_mongoc_reply"
external release : job -> unit = "burrow_mongoc_release" [@@noalloc]

let document = 3 (* among BSON's types *)

(* Of a job that is done, once. Its answer is read where libmongoc has it. *)
let answer job : outcome =
  let { whose; code; why; at; size; cursor } = reply job in
  let read () = Burrow_raw.Raw.value ~at ~size ~kind:document in
  match Fun.protect read ~finally:(fun () -> release job) with
  | answer -> { whose; code; why; answer; cursor }
  | exception Codec.Malformed why -> { whose = 3; code; why; answer = Document []; cursor }

external drop : job -> unit = "burrow_mongoc_drop" [@@noalloc]
external inbox : unit -> inbox = "burrow_mongoc_inbox"
external descriptor : inbox -> Unix.file_descr = "burrow_mongoc_descriptor" [@@noalloc]
external heard : inbox -> unit = "burrow_mongoc_heard" [@@noalloc]
external next : inbox -> int = "burrow_mongoc_next" [@@noalloc]
