open Query

type look = {
  collection : string;
  uuid : string;
  plan : Plan.about Plan.t;
  mutable times : int;
  passed : int array;
  mutable documents : int;
  mutable matched : int;
}

type t = {
  counts_stages : bool;
  mutable looks : look list;  (* the last one first *)
  mutable in_vain : look list;
  mutable fetched : int;
  mutable stages : (Bson.t * int ref) list;
  mutable written : int;
  mutable entered : int;
  mutable left : int;
}

let make ?(stages = false) () = { counts_stages = stages; looks = []; in_vain = []; fetched = 0; stages = []; written = 0; entered = 0; left = 0 }
let looks t = List.rev t.looks
let counts_stages t = t.counts_stages
let sum of_ t = List.fold_left (fun n look -> n + of_ look) 0 (t.looks @ t.in_vain)

(* reading all records of a collection reads no index *)
let keys_of look =
  let of_scan (at, n) (scan : _ Plan.scan) =
    let runs = List.length scan.runs in
    (at + runs, match scan.source with Records when Plan.is_everything scan -> n | _ -> Array.fold_left ( + ) n (Array.sub look.passed at runs))
  in
  if List.is_empty look.plan.scans then Array.fold_left ( + ) 0 look.passed else snd (List.fold_left of_scan (0, 0) look.plan.scans)

let keys t = sum keys_of t
let documents t = t.fetched + sum (fun look -> look.documents) t
let stages t = List.map (fun (stage, n) -> (stage, !n)) t.stages
let written t = t.written
let entered t = t.entered
let left t = t.left

(* ---- for who does the work ------------------------------------------------------------------------- *)

let alike (a : Plan.about Plan.t) (b : Plan.about Plan.t) =
  let same (a : Plan.about Plan.scan) (b : Plan.about Plan.scan) =
    List.compare_lengths a.runs b.runs = 0
    &&
    match (a.source, b.source) with
    | Records, Records -> Plan.is_everything a = Plan.is_everything b
    | Entries i, Entries j -> i.spec == j.spec
    | _ -> false
  in
  let near (a : Plan.about Plan.nearest) (b : Plan.about Plan.nearest) = a.index.spec == b.index.spec in
  let text (a : Plan.about Plan.searched) (b : Plan.about Plan.searched) = a.words.index.spec == b.words.index.spec && a.words.search.words = b.words.search.words in
  List.equal same a.scans b.scans && Option.equal near a.nearest b.nearest && Option.equal text a.text b.text

let places (plan : _ Plan.t) =
  let of_scan n (s : _ Plan.scan) = n + List.length s.runs and of_text (text : _ Plan.searched) = Text_index.places text.words.search in
  List.fold_left of_scan (if Option.is_some plan.nearest then 1 else Option.fold ~none:0 ~some:of_text plan.text) plan.scans

let look t ~uuid collection plan =
  match List.find_opt (fun look -> String.equal look.uuid uuid && alike look.plan plan) t.looks with
  | Some look -> look.times <- look.times + 1; look
  | None ->
    let look = { collection; uuid; plan; times = 1; passed = Array.make (places plan) 0; documents = 0; matched = 0 } in
    t.looks <- look :: t.looks;
    look

let instead t given_up plan =
  t.looks <- List.filter (( != ) given_up) t.looks;
  t.in_vain <- given_up :: t.in_vain;
  look t ~uuid:given_up.uuid given_up.collection plan

let again look n = look.times <- look.times + n

let read look passed ~documents =
  Array.iteri (fun i n -> look.passed.(i) <- look.passed.(i) + n) passed;
  look.documents <- look.documents + documents

let matched look n = look.matched <- look.matched + n

let fetched t n = t.fetched <- t.fetched + n

let through t pipeline =
  if not t.counts_stages then pipeline
  else begin
    let counts, pipeline = Aggregate.counted pipeline in
    t.stages <- counts;
    pipeline
  end

let together t numbers =
  let rec tell stages numbers = match (stages, numbers) with (_, came) :: stages, n :: numbers -> came := n; tell stages numbers | _ -> () in
  tell t.stages numbers

let write t ~entered ~left =
  t.written <- t.written + 1;
  t.entered <- t.entered + entered;
  t.left <- t.left + left
