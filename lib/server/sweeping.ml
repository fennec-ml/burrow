type t = { sw : Eio.Switch.t; mutable bytes : int; mutable at_work : bool }

let make ~sw = { sw; bytes = 0; at_work = false }
let mega = 1024 * 1024
let word = Sys.word_size / 8
let heap () = (Gc.quick_stat ()).heap_words * word
let cycles () = (Gc.quick_stat ()).major_collections

(* so many words are gone through in a fraction of a millisecond *)
let piece = 100_000

let a_while = 0.1
let somebody_asks ~since = Running.is_one_at_work () || Running.begun () <> since

(* Whoever asks goes first, and for a while behind that nothing is done here. It is over as well if so much was allocated meanwhile that OCaml has done it. *)
let rec in_pieces ~until ~since =
  if cycles () < until then
    if somebody_asks ~since then begin
      Eio_unix.sleep a_while;
      in_pieces ~until ~since:(Running.begun ())
    end
    else begin
      ignore (Gc.major_slice piece);
      Eio.Fiber.yield ();
      in_pieces ~until ~since
    end

let rec is_quiet ~tries =
  let since = Running.begun () in
  Eio_unix.sleep a_while;
  (not (somebody_asks ~since)) || (tries > 1 && is_quiet ~tries:(tries - 1))

let is_much t = t.bytes > 64 * mega && t.bytes > heap () / 4

(* What has died before a cycle begins is found in it, and swept in the one after that. But OCaml keeps the room, and does not even count it if it was that of a
   domain which is over. The system has it back only when the living values have been moved together. That is one pause for all, of some hundredths of a second
   where not much lives, and it is worth it only then. *)
let rec sweep t =
  let gone = t.bytes in
  t.bytes <- 0;
  in_pieces ~until:(cycles () + 3) ~since:0;
  if gone > 2 * heap () && heap () < 64 * mega && is_quiet ~tries:100 then Gc.compact ();
  if is_much t then sweep t

let left t bytes =
  t.bytes <- t.bytes + bytes;
  if is_much t && not t.at_work then begin
    t.at_work <- true;
    let go () = Fun.protect (fun () -> sweep t) ~finally:(fun () -> t.at_work <- false) in
    Burrow.Turns.alone (fun () -> Eio.Fiber.fork_daemon ~sw:t.sw (fun () -> go (); `Stop_daemon))
  end
