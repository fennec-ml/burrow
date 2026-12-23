open Query

type look = {
  collection : string;
  plan : Plan.about Plan.t;
  mutable times : int;
  passed : int array;
  mutable documents : int;
  mutable matched : int;
}

type t = {
  counts_stages : bool;
  mutable looks : look list;
  mutable in_vain : look list;
  mutable fetched : int;
  mutable stages : (Bson.t * int ref) list;
  mutable entered : int;
  mutable left : int;
}

let make ?(stages = false) () = { counts_stages = stages; looks = []; in_vain = []; fetched = 0; stages = []; entered = 0; left = 0 }
let looks t = List.rev t.looks
let sum of_ t = List.fold_left (fun n look -> n + of_ look) 0 (t.looks @ t.in_vain)

(* reading all records of a collection reads no index *)
let keys_of look =
  let of_scan (at, n) (scan : _ Plan.scan) =
    let runs = List.length scan.runs in
    (at + runs, match scan.source with Records when Plan.is_everything scan -> n | _ -> Array.fold_left ( + ) n (Array.sub look.passed at runs))
  in
  if look.plan.nearest <> None then look.passed.(0) else snd (List.fold_left of_scan (0, 0) look.plan.scans)

let keys t = sum keys_of t
let documents t = t.fetched + sum (fun look -> look.documents) t
let stages t = List.map (fun (stage, n) -> (stage, !n)) t.stages
let entered t = t.entered
let left t = t.left

(* ---- for who does the work ------------------------------------------------------------------------- *)

let alike (a : _ Plan.t) (b : _ Plan.t) =
  let same (a : _ Plan.scan) (b : _ Plan.scan) =
    List.compare_lengths a.runs b.runs = 0
    &&
    match (a.source, b.source) with
    | Records, Records -> Plan.is_everything a = Plan.is_everything b
    | Entries (i : Plan.about), Entries (j : Plan.about) -> i.spec == j.spec
    | _ -> false
  in
  let same_index (a : Plan.about Plan.nearest) (b : Plan.about Plan.nearest) = a.index.spec == b.index.spec in
  List.equal same a.scans b.scans && Option.equal same_index a.nearest b.nearest

let places (plan : _ Plan.t) = List.fold_left (fun n (s : _ Plan.scan) -> n + List.length s.runs) (if plan.nearest = None then 0 else 1) plan.scans

let look t collection plan =
  match List.find_opt (fun look -> String.equal look.collection collection && alike look.plan plan) t.looks with
  | Some look -> look.times <- look.times + 1; look
  | None ->
    let look = { collection; plan; times = 1; passed = Array.make (places plan) 0; documents = 0; matched = 0 } in
    t.looks <- look :: t.looks;
    look

let read look ~passed ~documents =
  Array.iteri (fun i n -> look.passed.(i) <- look.passed.(i) + n) passed;
  look.documents <- look.documents + documents

let in_vain t look =
  t.looks <- List.filter (( != ) look) t.looks;
  t.in_vain <- look :: t.in_vain

let match_ look n = look.matched <- look.matched + n

let by_key look ~found =
  look.passed.(0) <- look.passed.(0) + found;
  look.documents <- look.documents + found

let fetched t n = t.fetched <- t.fetched + n

let through t pipeline =
  if not t.counts_stages then pipeline
  else begin
    let counts, pipeline = Aggregate.counted pipeline in
    t.stages <- counts;
    pipeline
  end

let together t n = match t.stages with (_, arrived) :: _ -> arrived := n | [] -> ()

let move t ~entered ~left =
  t.entered <- t.entered + entered;
  t.left <- t.left + left
