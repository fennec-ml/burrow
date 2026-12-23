(* Each reads or writes one part at least, and says how much. *)
type way = {
  ready : unit -> unit;
  read : bytes -> int -> int -> int;
  write : bytes -> int -> int -> int;
  write_memory : Codec.memory -> int -> int -> int;
}

(* what came and was not asked for is in the room between [from] and [until] *)
type t = { way : way; room : bytes; mutable from : int; mutable until : int }

(* ---- a socket ----------------------------------------------------------------------------------------- *)

(* It is only waited for when the system has nothing, or has no room. *)
let rec at_once fd ~wait f =
  match f fd with
  | n -> n
  | exception Unix.Unix_error (EINTR, _, _) -> at_once fd ~wait f
  | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> wait fd; at_once fd ~wait f
  | exception Unix.Unix_error ((ECONNRESET | EPIPE | ENOTCONN | ETIMEDOUT), _, _) -> raise End_of_file

let reads arrivals fd f = Eio_unix.Fd.use_exn "read" fd (fun fd -> at_once fd ~wait:(Arrivals.await arrivals) f)

let socket arrivals fd =
  Eio_unix.Fd.use_exn "prepare" fd Unix.set_nonblock;
  let writes f = Eio_unix.Fd.use_exn "write" fd (fun fd -> at_once fd ~wait:Eio_unix.await_writable f) in
  { ready = (fun () -> Eio_unix.Fd.use_exn "wait" fd (Arrivals.await arrivals));
    read = (fun b at n -> reads arrivals fd (fun fd -> Unix.read fd b at n));
    write = (fun b at n -> writes (fun fd -> Unix.single_write fd b at n));
    write_memory = (fun m at n -> writes (fun fd -> Unix.single_write_bigarray fd m at n)) }

(* ---- TLS, and what else there may be ------------------------------------------------------------------------ *)

type beneath = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

(* It is Eio's flow, but for the waiting. *)
module Beneath = struct
  type t = { arrivals : Arrivals.t; fd : Eio_unix.Fd.t; flow : beneath }

  let read_methods = []

  let single_read t (b : Cstruct.t) =
    Eio.Fiber.yield ();
    match reads t.arrivals t.fd (fun fd -> Unix.read_bigarray fd b.buffer b.off b.len) with 0 -> raise End_of_file | n -> n

  let single_write t = Eio.Flow.single_write t.flow
  let copy t ~src = Eio.Flow.copy src t.flow
  let shutdown t = Eio.Flow.shutdown t.flow
  let close t = Eio.Resource.close t.flow
end

let handler = Eio.Resource.handler (H (Eio.Resource.Close, Beneath.close) :: Eio.Resource.bindings (Eio.Flow.Pi.two_way (module Beneath)))

let beneath_tls arrivals flow : beneath =
  let flow = (flow :> beneath) in
  match Eio_unix.Resource.fd_opt flow with
  | None -> flow
  | Some fd -> Eio_unix.Fd.use_exn "prepare" fd Unix.set_nonblock; Eio.Resource.T ({ Beneath.arrivals; fd; flow }, handler)

(* TLS sends each part as a record, and there are clients that do not take one of the full 16 KB. *)
let record = (16 * 1024) - 256

let flow flow =
  let in_ = Cstruct.create record in
  let gone f = try f () with Eio.Io (Eio.Net.E (Connection_reset _), _) -> raise End_of_file in
  let read b at n =
    let n = gone (fun () -> Eio.Flow.single_read flow (Cstruct.sub in_ 0 (min n record))) in
    Cstruct.blit_to_bytes in_ 0 b at n;
    n
  in
  let write part b at n =
    let n = min n record in
    gone (fun () -> Eio.Flow.write flow [ part b at n ]);
    n
  in
  { ready = ignore; read;
    write = write (fun b off len -> Cstruct.of_bytes ~off ~len b);
    write_memory = write (fun m off len -> Cstruct.of_bigarray ~off ~len m) }

(* ---- in --------------------------------------------------------------------------------------------------- *)

let room = 8 * 1024

let over arrivals f =
  let way = match Eio_unix.Resource.fd_opt f with Some fd -> socket arrivals fd | None -> flow f in
  { way; room = Bytes.create room; from = 0; until = 0 }

let there t = t.until - t.from
let read t b at n = match t.way.read b at n with 0 -> raise End_of_file | n -> n

let more t =
  if t.from > 0 then begin
    Bytes.blit t.room t.from t.room 0 (there t);
    t.until <- there t;
    t.from <- 0
  end;
  t.until <- t.until + read t t.room t.until (room - t.until)

let wait t = if there t = 0 then begin t.way.ready (); more t end

let take t b n =
  Bytes.blit t.room t.from b 0 n;
  t.from <- t.from + n

(* Anyone can announce much: there is room for what has come, and as much again. *)
let rec large t b ~have ~length =
  if have = length then b
  else if have < Bytes.length b then large t b ~have:(have + read t b have (Bytes.length b - have)) ~length
  else large t (Bytes.extend b 0 (min (length - have) have)) ~have ~length

let message t ~largest =
  (* who sends several at once lets others go on between them *)
  if there t = 0 then wait t else Eio.Fiber.yield ();
  while there t < 4 do more t done;
  let length = Frame.length t.room t.from in
  if length < Frame.header || length > largest then raise (Frame.Malformed (Printf.sprintf "a message of %d bytes" length));
  let whole =
    if length <= room then begin
      while there t < length do more t done;
      let whole = Bytes.create length in
      take t whole length;
      whole
    end
    else begin
      let have = there t in
      let first = Bytes.create (min length (max (2 * have) (64 * 1024))) in
      take t first have;
      large t first ~have ~length
    end
  in
  Bytes.unsafe_to_string whole

(* ---- out ---------------------------------------------------------------------------------------------------- *)

(* Others go on after so much of a long one. The system takes 64 KB at a time, in less time than Eio needs to see who the others are. *)
let turn = 1024 * 1024

let send t pieces =
  let left = ref turn in
  let rec go write at until =
    if at < until then begin
      if !left <= 0 then begin Eio.Fiber.yield (); left := turn end;
      let n = write at (until - at) in
      left := !left - n;
      go write (at + n) until
    end
  in
  let piece = function
    | Frame.Bytes (bytes, from, until) -> go (t.way.write bytes) from until
    | Memory (memory, until) -> go (t.way.write_memory memory) 0 until
  in
  List.iter piece pieces
