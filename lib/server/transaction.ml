open Burrow
open Query

type t = {
  number : int;
  all : all;
  began : float;
  told : committed:bool -> unit;
  mutable drafts : (string * Engine.t) list;
  mutable busy : Running.t option;
  mutable last : float; (* when it was last answered *)
  mutable bytes : int; (* that its drafts had then *)
  mutable over : bool;
}

and all = { open_ : (int, t) Hashtbl.t; most_bytes : int; mutable numbers : int; mutable bytes : int }

let none ~bytes = { open_ = Hashtbl.create 16; most_bytes = bytes; numbers = 0; bytes = 0 }

let start all ~over =
  let now = Unix.gettimeofday () in
  all.numbers <- all.numbers + 1;
  let t = { number = all.numbers; all; began = now; told = over; drafts = []; busy = None; last = now; bytes = 0; over = false } in
  Hashtbl.replace all.open_ t.number t;
  t

let is_over t = t.over
let began t = t.began

let weigh (t : t) bytes =
  t.all.bytes <- t.all.bytes + bytes - t.bytes;
  t.bytes <- bytes

let finish ?(committed = false) t =
  if not t.over then begin
    t.over <- true;
    Hashtbl.remove t.all.open_ t.number;
    weigh t 0;
    List.iter (fun (_, draft) -> Engine.end_draft draft) t.drafts;
    t.told ~committed
  end

let abort t why = match t.busy with Some running -> Running.end_ running 290 why | None -> finish t

(* ---- when there are too many ------------------------------------------------------------------------------------- *)

(* A database has places for 1024 states that somebody reads, and others need some, too. *)
let most_states = 500

(* It is the one whose client has been silent for the longest time that ends. *)
let rec make_room all name engine =
  if Engine.states engine >= most_states then begin
    let is_silent t = t.busy = None && List.mem_assoc name t.drafts in
    let longer _ t = function Some other when other.last <= t.last -> Some other | _ when is_silent t -> Some t | it -> it in
    match Hashtbl.fold longer all.open_ None with Some t -> finish t; make_room all name engine | None -> ()
  end

let check_memory t =
  weigh t (List.fold_left (fun n (_, draft) -> n + Engine.drafted draft) 0 t.drafts);
  if t.all.bytes > t.all.most_bytes then Refused.refuse 388 "transaction is too large and will not fit in the storage engine cache"

(* ---- what it does ---------------------------------------------------------------------------------------------------- *)

let engine t name find =
  match List.assoc_opt name t.drafts with
  | Some draft -> draft
  | None ->
    let refuse (other, _) = Refused.refuse 263 "a transaction of Burrow stays within one database, and this one is in '%s'" other in
    List.iter refuse t.drafts;
    let engine = find () in
    make_room t.all name engine;
    let draft = Engine.draft engine in
    t.drafts <- (name, draft) :: t.drafts;
    draft

let during t running f =
  t.busy <- Some running;
  Running.also running (fun () -> check_memory t);
  Fun.protect f ~finally:(fun () -> Running.also running ignore; t.busy <- None; t.last <- Unix.gettimeofday ())

let run t running f =
  let kept () =
    let answer = f () in
    match if not (Answer.has_errors answer) then check_memory t with () -> answer | exception e -> Answer.give_back answer; raise e
  in
  match during t running kept with
  | answer -> if Answer.has_errors answer then finish t; answer
  | exception e -> finish t; raise e

let commit t running ~by ~note =
  let bring () =
    Running.in_turn running (fun come ->
        let has_come = ref false in
        let pace () = if !has_come then Running.step running else begin has_come := true; come () end in
        List.iter (fun (_, draft) -> Engine.commit_draft draft ~by ~pace ~note ()) t.drafts)
  in
  match during t running bring with
  | () -> finish t ~committed:true
  | exception e -> finish t; raise e
