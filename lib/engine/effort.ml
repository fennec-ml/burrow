open Query

type look = {
  collection : string;
  plan : Plan.facts Plan.t;
  mutable times : int;
  passed : int array;
  mutable documents : int;
  mutable matched : int;
}

type t = {
  counts_stages : bool;
  mutable looks : look list;
  mutable fetched : int;
  mutable stages : (Bson.t * int ref) list;
  mutable entered : int;
  mutable left : int;
}

let make ?(stages = false) () = { counts_stages = stages; looks = []; fetched = 0; stages = []; entered = 0; left = 0 }
let looks t = List.rev t.looks
let sum of_ t = List.fold_left (fun n look -> n + of_ look) 0 t.looks

(* reading all records of a collection reads no index *)
let keys_of look =
  let of_scan n (scan : _ Plan.scan) passed = match scan.source with Records when Plan.is_everything scan -> n | _ -> n + passed in
  List.fold_left2 of_scan 0 look.plan.scans (Array.to_list look.passed)

let keys t = sum keys_of t
let documents t = t.fetched + sum (fun look -> look.documents) t
let stages t = List.map (fun (stage, n) -> (stage, !n)) t.stages
let entered t = t.entered
let left t = t.left

(* ---- for who does the work ------------------------------------------------------------------------- *)

let alike (a : _ Plan.t) (b : _ Plan.t) =
  let same (a : _ Plan.scan) (b : _ Plan.scan) =
    match (a.source, b.source) with
    | Records, Records -> Plan.is_everything a = Plan.is_everything b
    | Entries (i : Plan.facts), Entries (j : Plan.facts) -> i.spec == j.spec
    | _ -> false
  in
  List.equal same a.scans b.scans

let look t collection plan =
  match List.find_opt (fun look -> String.equal look.collection collection && alike look.plan plan) t.looks with
  | Some look -> look.times <- look.times + 1; look
  | None ->
    let look = { collection; plan; times = 1; passed = Array.make (List.length plan.scans) 0; documents = 0; matched = 0 } in
    t.looks <- look :: t.looks;
    look

let read look counts =
  look.documents <- look.documents + counts.(0);
  Array.iteri (fun i n -> look.passed.(i) <- n + counts.(i + 1)) look.passed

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
