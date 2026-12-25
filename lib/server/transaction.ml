open Burrow
open Query

type t = {
  number : int;
  all : all;
  began : float;
  told : committed:bool -> unit;
  mutable moment : Clock.time option; (* of its first statement: all of them see what there was then *)
  mutable held : (Engine.t * Engine.state) list; (* what there was in the databases that it has not asked for yet *)
  mutable drafts : (string * Engine.t) list;
  mutable busy : Running.t option;
  mutable last : float; (* when it was last answered *)
  mutable bytes : int; (* that its drafts had then *)
  mutable over : bool;
}

and all = {
  databases : unit -> (string * Engine.t) list;
  open_ : (int, t) Hashtbl.t;
  most_bytes : int;
  mutable numbers : int;
  mutable bytes : int;
  mutable together : string list; (* the databases of those that used several, the latest ones first *)
}

let none ~bytes ~databases = { databases; open_ = Hashtbl.create 16; most_bytes = bytes; numbers = 0; bytes = 0; together = [] }

let start all ~over =
  let now = Unix.gettimeofday () in
  all.numbers <- all.numbers + 1;
  let t = { number = all.numbers; all; began = now; told = over; moment = None; held = []; drafts = []; busy = None; last = now; bytes = 0; over = false } in
  Hashtbl.replace all.open_ t.number t;
  t

let is_over t = t.over
let is_busy t = t.busy <> None
let began t = t.began

let weigh (t : t) bytes =
  t.all.bytes <- t.all.bytes + bytes - t.bytes;
  t.bytes <- bytes

let finish ?(committed = false) t =
  if not t.over then begin
    t.over <- true;
    Hashtbl.remove t.all.open_ t.number;
    weigh t 0;
    List.iter (fun (_, state) -> Engine.forget state) t.held;
    t.held <- [];
    List.iter (fun (_, draft) -> Engine.end_draft draft) t.drafts;
    t.told ~committed
  end

let abort t why = match t.busy with Some running -> Running.end_ running 290 why | None -> finish t

(* What it has written is on the disk everywhere as soon as it is there in one of them. What it has only read can be from somebody who did not wait for that. *)
let safe_by t =
  let written, read = List.partition (fun (_, draft) -> Engine.has_written draft) t.drafts in
  List.map fst (List.filteri (fun k _ -> k = 0) written @ read)

(* ---- when there are too many ------------------------------------------------------------------------------------- *)

(* A database has places for 1024 states that somebody reads, and others need some, too. *)
let most_states = 500

(* Who has not asked for it yet lets go of it first. Then it is the one whose client has been silent for the longest time that ends. *)
let rec make_room all name engine =
  if Engine.states engine >= most_states then begin
    let longest_silent which =
      let longer _ t = function Some other when other.last <= t.last -> Some other | _ when t.busy = None && which t -> Some t | it -> it in
      Hashtbl.fold longer all.open_ None
    in
    match (longest_silent (fun t -> List.mem_assq engine t.held), longest_silent (fun t -> List.mem_assoc name t.drafts)) with
    | Some t, _ -> Engine.forget (List.assq engine t.held); t.held <- List.remove_assq engine t.held; make_room all name engine
    | None, Some t -> finish t; make_room all name engine
    | None, None -> ()
  end

let check_memory t =
  weigh t (List.fold_left (fun n (_, draft) -> n + Engine.drafted draft) 0 t.drafts);
  if t.all.bytes > t.all.most_bytes then Refused.refuse 388 "transaction is too large and will not fit in the storage engine cache"

(* ---- its moment ------------------------------------------------------------------------------------------------------ *)

let few = 16

(* What there is in every database is kept, which costs next to nothing. If there are many, only those are likely that were used together before. *)
let likely all name =
  let others = List.filter (fun (other, _) -> not (List.mem other [ name; "config"; "local" ])) (all.databases ()) in
  if List.compare_length_with others few < 0 then others
  else List.filter (fun (other, _) -> List.mem name all.together && List.mem other all.together) others

let begin_ t name engine =
  let all = Option.fold ~none:[] ~some:(fun engine -> [ (name, engine) ]) engine @ likely t.all name in
  List.iter (fun (name, engine) -> make_room t.all name engine) all;
  let moment, held = Engine.now (List.map snd all) in
  t.moment <- Some moment;
  t.held <- held

(* One that is only opened now was the same then, if its log has nothing since. *)
let opened all engine =
  let hold t =
    let is_the_same moment = Engine.log engine = None || Engine.oplog_at engine moment = Some (Engine.oplog_last engine) in
    if List.compare_length_with t.held few < 0 && Option.fold ~none:false ~some:is_the_same t.moment then t.held <- snd (Engine.now [ engine ]) @ t.held
  in
  List.iter hold (List.of_seq (Hashtbl.to_seq_values all.open_))

let gone () = Refused.refuse 246 "Unable to read from a snapshot due to pending collection catalog changes; please retry the operation."

(* As it was at that moment. If that was not kept, it has to be the same still, and there may have been nothing yet. *)
let as_it_was t name engine moment =
  match List.assq_opt engine t.held with
  | Some at -> t.held <- List.remove_assq engine t.held; Some (Engine.draft ~at engine)
  | None ->
    make_room t.all name engine;
    let was = if Engine.log engine = None then None else Engine.oplog_at engine moment in
    let draft = Engine.draft engine in
    if Option.is_some was && Option.get was = Engine.oplog_last draft then Some draft
    else begin
      Engine.end_draft draft;
      match was with Some { lsn = 0; _ } -> None | _ -> gone ()
    end

(* That it was asked for is known then even if this one has to end for it, so that it can have it the next time. *)
let remember t name =
  let names = name :: List.map fst t.drafts in
  if t.drafts <> [] then
    t.all.together <- List.filteri (fun k _ -> k < few) (names @ List.filter (fun other -> not (List.mem other names)) t.all.together)

let engine_opt t name find =
  match List.assoc_opt name t.drafts with
  | Some _ as draft -> draft
  | None ->
    let engine = find () in
    if Option.is_some engine then remember t name;
    if t.moment = None then begin_ t name engine;
    let draft = Option.bind engine (fun engine -> as_it_was t name engine (Option.get t.moment)) in
    Option.iter (fun draft -> t.drafts <- (name, draft) :: t.drafts) draft;
    draft

let engine t name get = match engine_opt t name (fun () -> Some (get ())) with Some draft -> draft | None -> gone ()

(* ---- what it does ---------------------------------------------------------------------------------------------------- *)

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
        Engine.commit_drafts (List.map snd t.drafts) ~by ~pace ~note ())
  in
  match during t running bring with
  | () -> finish t ~committed:true
  | exception e -> finish t; raise e
