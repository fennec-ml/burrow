open Burrow
open Query

(* ---- the command --------------------------------------------------------------------------------------- *)

let fields = Fields.[ ("profile", Number); ("slowms", Number); ("sampleRate", Any); ("filter", Any); ("slowinprogms", Number) ]
let wanted (ask : Ask.t) = match Fields.number ask.cmd ask.name with Some ((0 | 1 | 2) as level) -> Some level | _ -> None
let sets_level ask = match wanted ask with Some (1 | 2) -> true | _ -> false

let sample_rate (ask : Ask.t) =
  let rate v =
    match Bson.as_float v with
    | Some rate when rate >= 0. && rate <= 1. -> rate
    | Some _ -> Refused.refuse 2 "'sampleRate' must be between 0.0 and 1.0 inclusive"
    | None -> Fields.wrong "profile.sampleRate" v "s '[decimal, int, long, double]'"
  in
  if Fields.there ask.cmd "sampleRate" then Option.map rate (Bson.get ask.cmd "sampleRate") else None

let filter (ask : Ask.t) ~was : Profiles.filter option =
  match Bson.get ask.cmd "filter" with
  | None -> was
  | Some (String "unset") -> None
  | Some (Document _ as selector) -> Some (Profiles.filter selector)
  | Some _ -> Refused.refuse 2 "Expected an object, or the string 'unset'."

let note_on_filters = "When a filter expression is set, slowms and sampleRate are not used for profiling and slow-query log lines."

(* what is told is how it was before *)
let run (ask : Ask.t) =
  let { Server.tuning; profiles; _ } = ask.server in
  let was = Profiles.of_ profiles ask.db and slow_ms = Option.value ~default:Tuning.usual_slow_ms tuning.slow_ms and rate = tuning.sample_rate in
  let filter = filter ask ~was:was.filter and new_rate = sample_rate ask in
  if sets_level ask then Profiles.prepare profiles ask.db;
  Profiles.set profiles ask.db { level = Option.value ~default:was.level (wanted ask); filter };
  Option.iter (fun ms -> tuning.slow_ms <- Some ms) (Fields.number ask.cmd "slowms");
  Option.iter (fun rate -> tuning.sample_rate <- rate) new_rate;
  let shown = match was.filter with Some filter -> [ ("filter", filter.shown) ] | None -> [] in
  Answer.values
    ([ ("was", Bson.Int was.level); ("slowms", Int slow_ms); ("slowinprogms", Int64 5000L); ("sampleRate", Float rate) ]
    @ shown
    @ if was.filter <> None || filter <> None then [ ("note", Bson.str note_on_filters) ] else [])

(* ---- what is done ------------------------------------------------------------------------------------------- *)

let tell (ask : Ask.t) result ~seconds =
  let { Performed.origin; stages; keys; documents; returned; failed; _ } = Performed.whole ask result ~seconds in
  let plan = Option.map Stages.summary stages and error = Option.map (fun (e : Answer.error) -> (e.code, e.why)) failed in
  Peer.tell ask.peer (Slow { command = ask.name; db = ask.db; seconds; asked = Message.for_others ask.cmd; origin; plan; keys; documents; returned; error })

let is_on (server : Server.t) = Profiles.any server.profiles

(* Whether an operation is worth to be told, by its time or by what its database asks for; and it is recorded if it is to be. *)
let judge (ask : Ask.t) (op : Performed.t) =
  let { Server.tuning; profiles; _ } = ask.server in
  let { Profiles.level; filter } = Profiles.of_ profiles op.db and document = lazy (Performed.document ask op) in
  let told = match filter with Some filter -> filter.matches (Lazy.force document) | None -> Tuning.is_slow tuning op.seconds && Tuning.is_in_sample tuning in
  if level = 2 || (level = 1 && told) then Profiles.record profiles ~db:op.db (Lazy.force document);
  told

let is_judged (ask : Ask.t) ~about ~slow =
  let asks db = let { Profiles.level; filter } = Profiles.of_ ask.server.profiles db in level = 2 || filter <> None || (level = 1 && slow) in
  let databases () = match about ask with [] | (exception Refused.Refused _) -> [ ask.db ] | databases -> databases in
  is_on ask.server && Performed.is_recorded ask.name && List.exists asks (databases ())

let note (ask : Ask.t) ~about result =
  let tuning = ask.server.tuning and seconds = Running.worked ask.running in
  let slow = Tuning.is_slow tuning seconds in
  let slow =
    if is_judged ask ~about ~slow then List.exists Fun.id (List.map (judge ask) (Performed.of_command ask result ~seconds))
    else slow && Tuning.is_in_sample tuning
  in
  if Tuning.is_told tuning ~slow then tell ask result ~seconds

(* ---- to read of it ---------------------------------------------------------------------------------------------- *)

let is_about_it (ask : Ask.t) =
  let is v = v = Bson.String Kind.profile in
  match ask.cmd with Document (("getMore", _) :: _) -> Option.fold ~none:false ~some:is (Bson.get ask.cmd "collection") | Document ((_, v) :: _) -> is v | _ -> false

(* What is recorded is written when nobody else writes, and that is not before an open transaction is over. *)
let settle (ask : Ask.t) =
  let is_held () = Option.fold ~none:false ~some:(fun e -> Engine.transaction_held_for e <> None) (Server.find ask.server ask.db) in
  if Profiles.any ask.server.profiles && is_about_it ask && not (is_held ()) then
    Running.waiting ask.running (fun () -> Profiles.settle ask.server.profiles)
