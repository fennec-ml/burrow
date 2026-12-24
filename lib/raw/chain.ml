open Query

type found = Made of Bson.t Seq.t | Written of Raw.t list Seq.t

let decoded ?only batches = let decode = Raw.decode ?only in Seq.concat_map (fun batch -> Seq.map decode (List.to_seq batch)) batches

(* What the next stages ask of the groups: how many there are, or a calculation and the stages behind it. *)
type step = Number of (int -> Bson.t list) * Aggregate.t | Next of Calculation.t * Aggregate.t | Documents

let step ~(vars : Vars.t) test (find : Aggregate.find) rest =
  let collation = vars.collation in
  let in_order sorter ~skip ~most =
    match Calculation.of_order ?collation ?test sorter ~skip ~most with Some it -> Next (it, rest) | None -> Documents
  in
  match find with
  | { sort = Document []; skip = 0; limit = None; _ } -> (
    let grouped (front, by, after) = Option.map (fun asked -> Next (asked, after)) (Calculation.of_grouping ?collation ?test ~front by) in
    match Aggregate.counting rest with
    | Some (counted, after) -> Number (counted, after)
    | None -> (
      match (Option.bind (Aggregate.grouping rest) grouped, test) with
      | Some next, _ -> next
      | None, Some _ -> in_order Sorter.none ~skip:0 ~most:max_int
      | None, None -> Documents))
  | { sort; skip; limit; _ } ->
    (* no score lies beside a group, and to sort by one is no mistake *)
    in_order (Sorter.compile ~vars:{ vars with meta = Scored.lost } sort) ~skip ~most:(Option.value ~default:max_int limit)

let go_on ?(few = 16) ~hold ~pace ~(vars : Vars.t) t ~close stages ~give =
  let rec go t close stages =
    if Aggregate.is_empty stages || Aggregate.scored stages || Calculate.count t <= few then leave t close stages
    else
      let find, rest = Aggregate.split stages in
      let selector = if find.selector = Document [] then None else Some (Matcher.compile ~vars find.selector) in
      let test = Option.map Raw.test selector in
      let next asked =
        let matches selector = let decode = Raw.decode ?only:(Matcher.paths selector) in fun raw -> pace (); Matcher.matches selector (decode raw) in
        let next = Calculate.begin_ ?collation:vars.collation ~pace ~matches:(Option.fold ~none:(Fun.const true) ~some:matches selector) asked in
        let close_next = hold (fun () -> Calculate.close next) in
        Calculate.take next t;
        match asked.result with
        | Rows _ -> (next, fun () -> close_next (); close ())
        | Groups _ | Number -> close (); (next, close_next)
      in
      match step ~vars test find rest with
      | Documents -> leave t close stages
      | Next (asked, after) -> let next, close = next asked in go next close after
      | Number (counted, after) ->
        let n =
          match test with
          | None -> Calculate.count t
          | Some test -> let next, close = next (Calculation.of_test ?collation:vars.collation test) in let n = Calculate.arrived next in close (); n
        in
        close ();
        give after (Made (List.to_seq (counted n)))
  and leave t close stages =
    let found = give stages (Written (Calculate.documents t)) in
    close ();
    found
  in
  go t close stages
