type sink = { push : Bson.t -> bool; finish : unit -> unit }
type stage = sink -> sink

let feed docs out =
  ignore (Seq.for_all out.push docs);
  out.finish ()

let run ?(most = max_int) stage docs =
  let l = ref [] and n = ref 0 in
  let push doc =
    incr n;
    if !n > most then Refused.refuse 292 "more than %d documents for one query" most;
    l := doc :: !l;
    true
  in
  feed docs (stage { push; finish = ignore });
  List.rev !l

let up_to most give =
  let l = ref [] and n = ref 0 in
  give { push = (fun doc -> l := doc :: !l; incr n; !n <= most); finish = ignore };
  if !n > most then None else Some (List.rev !l)

let all give = Option.get (up_to max_int give)
let compose stages out = List.fold_right (fun stage out -> stage out) stages out
let map f out = { out with push = (fun doc -> out.push (f doc)) }
let filter test out = { out with push = (fun doc -> (not (test doc)) || out.push doc) }
let filter_map f out = { out with push = (fun doc -> match f doc with Some doc -> out.push doc | None -> true) }

let skip n out =
  let left = ref n in
  { out with push = (fun doc -> if !left > 0 then (decr left; true) else out.push doc) }

let limit n out =
  let left = ref n in
  { out with push = (fun doc -> decr left; out.push doc && !left > 0) }

let runs is_same f out =
  let run = ref [] and wants = ref true in
  let flush () =
    let docs = List.rev !run in
    run := [];
    wants := List.for_all out.push (f docs)
  in
  let push doc =
    (match !run with last :: _ when not (is_same last doc) -> flush () | _ -> ());
    run := doc :: !run;
    !wants
  in
  { push; finish = (fun () -> if !wants then flush (); out.finish ()) }

type gathering = { add : Bson.t -> unit; result : unit -> Bson.t Seq.t }

let gather make out =
  let g = make () in
  { push = (fun doc -> g.add doc; true); finish = (fun () -> feed (g.result ()) out) }

let batches ~most f out =
  let size = ref 128 and docs = ref [] and n = ref 0 in
  let flush () =
    let batch = List.rev !docs in
    docs := [];
    n := 0;
    size := Int.min most (2 * !size);
    batch = [] || List.for_all out.push (f batch)
  in
  let wants = ref true in
  let push doc =
    docs := doc :: !docs;
    incr n;
    if !n = !size then wants := flush ();
    !wants
  in
  { push; finish = (fun () -> if !wants then ignore (flush ()); out.finish ()) }
