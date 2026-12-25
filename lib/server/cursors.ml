open Burrow
open Query

type piped = { from : Engine.cursor; through : Aggregate.t; mutable coming : Bson.t list; mutable over : Bson.t list; mutable wrong : exn option }

type source =
  | Found of { from : Engine.cursor; mutable most : int; by_id : bool }
  | Piped of piped
  | Tail of {
      next : pace:(unit -> unit) -> effort:Effort.t -> docs:int -> string list;
      at_end : unit -> bool;
      again : (seconds:float -> (unit -> string list option) -> string list option) option;
    }
  | Ready of { mutable rest : string list }
  | Listed of { mutable rest : string list }
  | Changes of Changes.t

type cursor = {
  id : int64;
  ns : string;
  owner : string;
  session : string option;
  transaction : int64 option;
  snapshot : Snapshots.state option;
  asked : Bson.t;
  source : source;
  bytes : int;
  since : float;
  no_timeout : bool;
  rest : unit -> unit;
  mutable left : float;
  mutable used : float;
  mutable busy : Running.t option;
}

let found from ~limit (selector : Bson.t) =
  let by_id = match selector with Document [ ("_id", v) ] -> not (Matcher.is_condition v) | _ -> false in
  Found { from; most = (match limit with Some 0 | None -> max_int | Some limit -> limit); by_id }

type t = { table : (int64, cursor) Hashtbl.t; most_bytes : int; leaves : int -> unit; mutable bytes : int; mutable opened : int; mutable timed_out : int }

let create ?(most_bytes = 512 * 1024 * 1024) ?(leaves = ignore) () = { table = Hashtbl.create 16; most_bytes; leaves; bytes = 0; opened = 0; timed_out = 0 }
let count t = Hashtbl.length t.table
let to_list t = List.of_seq (Hashtbl.to_seq_values t.table)

(* ---- what a server can keep ------------------------------------------------------------------------- *)

let most = 10_000

let rec new_id t =
  let id = Int64.logand (String.get_int64_le (Mirage_crypto_rng.generate 8) 0) Int64.max_int in
  if id = 0L || Hashtbl.mem t.table id then new_id t else id

let close = function Changes changes -> Changes.close changes | Found _ | Piped _ | Tail _ | Ready _ | Listed _ -> ()

let remove t c =
  if Hashtbl.mem t.table c.id then begin
    Hashtbl.remove t.table c.id;
    t.bytes <- t.bytes - c.bytes;
    t.leaves c.bytes;
    close c.source
  end

(* one that is under way ends as soon as it can *)
let kill t c =
  Option.iter (fun running -> Running.end_ running 237 "operation was interrupted") c.busy;
  remove t c

let add t ~ns ~owner ?session ?transaction ?snapshot ~asked ?(no_timeout = false) ?(rest = ignore) ?(left = infinity) source =
  let bytes =
    match source with
    | Ready { rest } | Listed { rest } -> List.fold_left (fun n doc -> n + String.length doc) 0 rest
    | Found { from; _ } | Piped { from; _ } -> Engine.held from
    | Tail _ | Changes _ -> 0
  in
  if count t >= most then Refused.refuse 146 "there are %d open cursors, and no more are possible" most;
  if t.bytes + bytes > t.most_bytes then Refused.refuse 146 "the results that open cursors keep are too large in all";
  t.bytes <- t.bytes + bytes;
  t.opened <- t.opened + 1;
  let id = new_id t and now = Unix.gettimeofday () in
  Hashtbl.replace t.table id
    { id; ns; owner; session; transaction; snapshot; asked; source; bytes; since = now; no_timeout; rest; left; used = now; busy = None };
  id

(* ---- using one ----------------------------------------------------------------------------------------- *)

let find t ~owner id = match Hashtbl.find_opt t.table id with Some c when c.owner = owner -> Some c | _ -> None

let using t ~owner ~running id f =
  match find t ~owner id with
  | None -> Refused.refuse 43 "cursor id %Ld not found" id
  | Some { busy = Some _; _ } -> Refused.refuse 143 "cursor id %Ld is already in use" id
  | Some c ->
    c.busy <- Some running;
    Fun.protect (fun () -> f c) ~finally:(fun () -> c.busy <- None; c.used <- Unix.gettimeofday (); c.rest ())

let spend c seconds = c.left <- c.left -. seconds

(* ---- the end of them ------------------------------------------------------------------------------------- *)

let those t which = List.filter which (to_list t)
let end_sessions t which = List.iter (kill t) (those t (fun c -> Option.fold ~none:false ~some:which c.session))

let end_transaction t key = List.iter (remove t) (those t (fun c -> c.transaction <> None && c.session = Some key))

(* one of a session lasts as long as that *)
let expire t ~known ~unused_ms =
  let now = Unix.gettimeofday () in
  let ended c =
    c.busy = None && match c.session with Some key -> not (known key) | None -> (not c.no_timeout) && now -. c.used > float_of_int unused_ms /. 1000.
  in
  let ended = those t ended in
  t.timed_out <- t.timed_out + List.length ended;
  List.iter (remove t) ended

(* ---- in numbers -------------------------------------------------------------------------------------------- *)

let bson t =
  let long n = Bson.Int64 (Int64.of_int n) in
  let those which = long (List.length (those t which)) in
  let now = Bson.doc [ ("noTimeout", those (fun c -> c.no_timeout)); ("pinned", those (fun c -> c.busy <> None)); ("total", long (count t)) ] in
  Bson.doc [ ("open", now); ("timedOut", long t.timed_out); ("totalOpened", long t.opened) ]
